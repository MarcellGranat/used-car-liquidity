library(tidyverse)
library(survival)
library(glmnet)
library(recipes)

FINAL_OBSERVATION_DATE <- readRDS("robustness_data/00_final_observation_date.rds")
id_summary_df <- readRDS("robustness_data/00_id_summary.rds")

load("data/surv_raw_df.RData")
load("data/fair_prices_df.RData")
load("data/setup.RData")
load("data/unsold_cars.RData")

LOG_PRICE_MEAN <- mean(log(training_df$price))
LOG_PRICE_SD <- sd(log(training_df$price))

unsold_chunk <- fair_prices_df %>% ungroup() %>% filter(m == max(m))
fair_price_unsold_df <- bind_cols(unsold_chunk$id[[1]], unsold_chunk$fit[[1]]) %>%
  transmute(id, fair_price = exp(.pred * LOG_PRICE_SD + LOG_PRICE_MEAN))
rm(fair_prices_df, unsold_chunk)
invisible(gc())

censored_pop_df <- last_prices_unsold_df %>%
  rename(date_start = start, date_end = end, offer_price = price) %>%
  inner_join(fair_price_unsold_df, by = "id") %>%
  left_join(cars_unsold_df, by = "id") %>%
  left_join(accessories_unsold_df, by = "id") %>%
  mutate(
    duration = as.numeric(date_end - date_start),
    price_diff = offer_price / fair_price,
    sold = date_end < FINAL_OBSERVATION_DATE
  ) %>%
  drop_na(offer_price, fair_price)

sold_df <- mutate(surv_raw_df, sold = TRUE) %>%
  mutate(across(where(is.factor), as.character))
censored_chr_df <- censored_pop_df %>%
  mutate(across(where(is.factor), as.character))

full_df <- bind_rows(sold_df, censored_chr_df) %>%
  mutate(across(where(is.character) & !id, as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
rm(sold_df, censored_chr_df, censored_pop_df, surv_raw_df, total_surv_df)
invisible(gc())
cat("full_df (right-censored, all listings):", nrow(full_df), "rows\n")

# --- average price per id, for the "average listing price" variant --------
raw_panel_df <- read_rds("robustness_data/00_raw_price_panel.rds")
avg_price_df <- raw_panel_df %>%
  filter(id %in% full_df$id) %>%
  group_by(id) %>%
  summarise(avg_price = mean(price, na.rm = TRUE), .groups = "drop")
rm(raw_panel_df)
invisible(gc())

full_df <- full_df %>%
  left_join(id_summary_df %>% select(id, initial_price, final_price = max_price, n_price_changes), by = "id") %>%
  left_join(avg_price_df, by = "id") %>%
  mutate(
    has_price_change = n_price_changes > 0,
    price_diff_initial = initial_price / fair_price,
    price_diff_avg = avg_price / fair_price
    # price_diff (final/offer price) is already present from the baseline construction
  )

cat("Listings with any price change:", sum(full_df$has_price_change, na.rm = TRUE),
    "of", nrow(full_df), "\n")

NON_PREDICTOR_COLS <- c(
  "id", "date_start", "date_end", "duration", "sold",
  "initial_price", "final_price", "n_price_changes", "avg_price",
  "has_price_change", "price_diff_initial", "price_diff_avg"
)

select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, sum(.data$duration > 0)))
  x_cv <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>% recipe() %>% step_dummy(all_nominal()) %>%
    prep() %>% juice() %>% as.matrix()
  y_cv <- cv_df %>% transmute(time = duration, status = sold) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = sold) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

oos_concordance_cox <- function(.data, terms, k = 5L, seed = 123L) {
  set.seed(seed)
  df    <- .data %>% filter(duration > 0)
  n     <- nrow(df)
  folds <- sample(rep(seq_len(k), length.out = n))
  num_t <- df %>% select(all_of(terms)) %>% select(where(is.numeric)) %>% names()
  oof_lp <- numeric(n)
  for (fold in seq_len(k)) {
    tr <- df[folds != fold, ]
    te <- df[folds == fold, ]
    ctrs <- setNames(sapply(num_t, function(v) mean(tr[[v]], na.rm = TRUE)), num_t)
    sds  <- setNames(sapply(num_t, function(v) sd(tr[[v]],   na.rm = TRUE)), num_t)
    tr_d <- tr %>% select(all_of(terms), duration, sold)
    te_d <- te %>% select(all_of(terms), duration, sold)
    for (v in num_t) { tr_d[[v]] <- (tr_d[[v]] - ctrs[[v]]) / sds[[v]]; te_d[[v]] <- (te_d[[v]] - ctrs[[v]]) / sds[[v]] }
    oof_lp[folds == fold] <- predict(coxph(Surv(duration, sold) ~ ., data = tr_d), newdata = te_d, type = "lp")
  }
  conc <- concordance(Surv(df$duration, df$sold) ~ oof_lp)$concordance
  max(conc, 1 - conc)
}

fit_scenario <- function(.data, terms, price_diff_col, label) {
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  prep_df <- .data %>%
    filter(duration > 0) %>%
    mutate(price_diff = .data[[price_diff_col]]) %>%
    select(all_of(terms), duration, sold) %>%
    drop_na()
  design_df <- prep_df %>%
    mutate(across(where(is.numeric) & !any_of(c("duration", "sold")), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  message("  OOS concordance: ", label, " ", Sys.time())
  conc_oos  <- oos_concordance_cox(prep_df, terms)
  ph        <- tryCatch(cox.zph(fit), error = function(e) NULL)
  ph_price  <- if (!is.null(ph)) ph$table["price_diff", "p"] else NA_real_
  ph_global <- if (!is.null(ph)) ph$table["GLOBAL",     "p"] else NA_real_
  broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term == "price_diff") %>%
    transmute(
      scenario = label,
      n = fit$n, n_events = fit$nevent,
      hr_per_1sd = estimate, se = std.error, conf.low, conf.high, p.value,
      concordance = conc_oos,
      ph_pval = ph_price, ph_global = ph_global
    )
}

# Main spec: fixed-price listings only (no price change), using final/offer price
fixed_price_df <- filter(full_df, !has_price_change)
cox_terms <- select_cox_terms(fixed_price_df)
cat("Selected", length(cox_terms), "terms from the fixed-price-only sample.\n")

scenario_fixed <- fit_scenario(fixed_price_df, cox_terms, "price_diff", "fixed-price listings only (main spec)")
scenario_all_final <- fit_scenario(full_df, cox_terms, "price_diff", "all listings, price-to-value via final/offer price")
scenario_all_initial <- fit_scenario(full_df, cox_terms, "price_diff_initial", "all listings, price-to-value via initial listing price")
scenario_all_avg <- fit_scenario(full_df, cox_terms, "price_diff_avg", "all listings, price-to-value via average listing price")

comparison_df <- bind_rows(scenario_fixed, scenario_all_final, scenario_all_initial, scenario_all_avg)
print(comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, "robustness_data/03_price_change_comparison.csv")

write_lines(
  c(
    "Price-change robustness -- note",
    "================================",
    str_glue("{sum(full_df$has_price_change, na.rm = TRUE)} of {nrow(full_df)} listings ({round(100*mean(full_df$has_price_change, na.rm=TRUE),1)}%) had at least one price change."),
    "A full time-varying-covariate Cox model (daily price-to-value as a function of time) was not built here:",
    "the raw daily price panel (robustness_data/00_raw_price_panel.rds) supports it in principle, but constructing",
    "a counting-process-style (start, stop, price_diff(t)) dataset for ~580k listings is a substantially larger,",
    "non-minimal change to the pipeline. Per CONTEXT.md's fallback, simpler robustness specs are reported instead:",
    "price-to-value computed from the initial listing price and from the average listing price, alongside the",
    "existing final/offer-price-based specification, all on the same (fixed-price + price-changed) sample.",
    "Compare against the fixed-price-only main specification in the first row of the CSV."
  ),
  "robustness_data/03_price_change_note.txt"
)
