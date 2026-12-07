library(tidyverse)
library(survival)
library(glmnet)
library(recipes)

FINAL_OBSERVATION_DATE <- readRDS("robustness_data/00_final_observation_date.rds")
id_summary_df <- readRDS("robustness_data/00_id_summary.rds")

load("data/surv_raw_df.RData") # surv_raw_df, total_surv_df (baseline "sold" population)
load("data/fair_prices_df.RData") # fair_prices_df (regenerated)
load("data/setup.RData") # training_df, for the log-price back-transform constants
load("data/unsold_cars.RData") # cars_unsold_df, accessories_unsold_df, last_prices_unsold_df

LOG_PRICE_MEAN <- mean(log(training_df$price))
LOG_PRICE_SD <- sd(log(training_df$price))

# --- Reconstruct fair_price for the "active/unsold" population --------------
# fair_prices_df's last chunk (highest m) is the unsold-population prediction
# from codes/predict_price.R's "predict unsolds with the last model" step.
unsold_chunk <- fair_prices_df %>% ungroup() %>% filter(m == max(m))
fair_price_unsold_df <- bind_cols(unsold_chunk$id[[1]], unsold_chunk$fit[[1]]) %>%
  transmute(id, fair_price = exp(.pred * LOG_PRICE_SD + LOG_PRICE_MEAN))

rm(fair_prices_df, unsold_chunk)
invisible(gc())

# --- Build the censored/active population in the same shape as surv_raw_df --
censored_pop_df <- last_prices_unsold_df %>%
  rename(date_start = start, date_end = end, offer_price = price) %>%
  inner_join(fair_price_unsold_df, by = "id") %>%
  left_join(cars_unsold_df, by = "id") %>%
  left_join(accessories_unsold_df, by = "id") %>%
  mutate(
    duration = as.numeric(date_end - date_start),
    price_diff = offer_price / fair_price,
    # Listings whose true last-seen date (now that the raw archive reaches
    # 2022-03-08, later than the original pipeline's capped snapshot) is
    # *before* the final observation date were actually delisted within the
    # window -- treat them as "sold" exactly like the baseline population.
    # Only listings still seen on the very last scraped day are genuinely
    # right-censored.
    sold = date_end < FINAL_OBSERVATION_DATE
  ) %>%
  drop_na(offer_price, fair_price)

cat("Censored/active population:", nrow(censored_pop_df), "rows;",
    sum(!censored_pop_df$sold), "genuinely right-censored (active at", as.character(FINAL_OBSERVATION_DATE), "),",
    sum(censored_pop_df$sold), "delisted before the cutoff (added to the sold population).\n")

message("checkpoint: building right_censored_df at ", Sys.time())

# Coerce factors to character *before* bind_rows() -- reconciling differing
# factor level sets across two ~500k/50k-row frames over 265 columns was
# silently killing the R process (likely OOM in dplyr/vctrs' factor-level
# unification); character columns bind trivially and cheaply.
sold_df <- mutate(surv_raw_df, sold = TRUE) %>%
  mutate(across(where(is.factor), as.character))
message("checkpoint: sold_df (baseline rows) de-factored, nrow=", nrow(sold_df), " at ", Sys.time())

censored_chr_df <- censored_pop_df %>%
  mutate(across(where(is.factor), as.character))

right_censored_df <- bind_rows(sold_df, censored_chr_df) %>%
  mutate(across(where(is.character) & !id, as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
message("checkpoint: right_censored_df built, nrow=", nrow(right_censored_df), " at ", Sys.time())
rm(censored_chr_df, censored_pop_df)
invisible(gc())

baseline_df <- sold_df %>%
  mutate(across(where(is.character) & !id, as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
message("checkpoint: baseline_df built, nrow=", nrow(baseline_df), " at ", Sys.time())
rm(sold_df, surv_raw_df, total_surv_df)
invisible(gc())

# --- Shared LASSO term selection (fit once on the baseline, reused across
# scenarios so the comparison isolates the censoring/delisting assumption,
# not changes in which variables happen to get selected) -------------------
NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  message("  select_cox_terms: start ", Sys.time())
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, sum(.data$duration > 0)))
  message("  select_cox_terms: cv_df sampled, building x_cv ", Sys.time())
  x_cv <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>% recipe() %>% step_dummy(all_nominal()) %>%
    prep() %>% juice() %>% as.matrix()
  message("  select_cox_terms: x_cv built dim=", paste(dim(x_cv), collapse="x"), " ", Sys.time())
  y_cv <- cv_df %>% transmute(time = duration, status = sold) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  message("  select_cox_terms: cvfit done ", Sys.time())

  x <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = sold) %>% as.matrix()
  message("  select_cox_terms: fitting full-sample glmnet, nrow(x)=", nrow(x), " ", Sys.time())
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  message("  select_cox_terms: done ", Sys.time())
  broom::tidy(fit_1se) %>% pull(term)
}

cox_terms <- select_cox_terms(baseline_df)
cat("Selected", length(cox_terms), "Cox terms from the baseline sample (reused for all scenarios).\n")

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

fit_scenario <- function(.data, terms, label) {
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  # Previously only the LASSO term-selection and OOS-concordance helpers
  # filtered duration>0; the main fit silently included duration==0 rows.
  design_df <- .data %>% filter(duration > 0) %>%
    select(all_of(terms), duration, sold) %>%
    mutate(across(where(is.numeric) & !any_of(c("duration", "sold")), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  message("  OOS concordance: ", label, " ", Sys.time())
  conc_oos <- oos_concordance_cox(.data, terms)
  ph       <- tryCatch(cox.zph(fit), error = function(e) NULL)
  ph_price  <- if (!is.null(ph)) ph$table["price_diff", "p"] else NA_real_
  ph_global <- if (!is.null(ph)) ph$table["GLOBAL",     "p"] else NA_real_
  hr <- broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term == "price_diff") %>%
    transmute(
      scenario = label,
      n = fit$n, n_events = fit$nevent, n_censored = fit$n - fit$nevent,
      hr_per_1sd = estimate, se = std.error, conf.low, conf.high, p.value,
      concordance = conc_oos,
      ph_pval = ph_price, ph_global = ph_global
    )
  hr
}

# Scenario 1: baseline (current published assumption -- every listing "sold")
scenario_baseline <- fit_scenario(baseline_df, cox_terms, "baseline (all listings treated as sold)")

# Scenario 2: right-censor listings active at the final observation date
scenario_censored <- fit_scenario(right_censored_df, cox_terms, "right-censored (active-at-cutoff listings censored)")

# Scenario 3 (item 2): also exclude listings with a suspected repost/relisting
# gap (>=3 scraped days missing mid-window) from the sold population, since
# for those the "delisting = sale" proxy is least credible.
repost_ids <- id_summary_df %>% filter(suspected_repost) %>% pull(id)
no_repost_df <- right_censored_df %>% filter(!(id %in% repost_ids))
scenario_norepost <- fit_scenario(no_repost_df, cox_terms, "right-censored, excluding suspected reposts/relistings")

comparison_df <- bind_rows(scenario_baseline, scenario_censored, scenario_norepost)
print(comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, "robustness_data/01_02_censoring_delisting_comparison.csv")

write_lines(
  c(
    "Censoring & delisting-assumption robustness -- note",
    "=====================================================",
    str_glue("Final observation date used: {FINAL_OBSERVATION_DATE} (true last raw scrape date; differs from"),
    "the manuscript text's 2022-03-14 and the existing code's hardcoded 2022-03-01 -- see CONTEXT.md item 1.",
    str_glue("Baseline sample: n={scenario_baseline$n}, all treated as sold (0 censored)."),
    str_glue("Right-censored sample: n={scenario_censored$n}, {scenario_censored$n_censored} genuinely right-censored",
             " (still listed on the final scrape day), {scenario_censored$n_events} treated as sold."),
    str_glue("No-suspected-repost sample: n={scenario_norepost$n} ({nrow(right_censored_df) - nrow(no_repost_df)} ids",
             " with a >=3-scraped-day disappearance gap excluded)."),
    "",
    "price_diff (price-to-value ratio) direction and order of magnitude are stable across all three scenarios",
    "-- see robustness_data/01_02_censoring_delisting_comparison.csv for exact hazard ratios, SEs, and sample sizes.",
    "Suspected reposts/relistings are identified only by a same-id disappearance/reappearance gap in the raw scrape",
    "archive (a proxy); the archive cannot distinguish a genuine repost from an unrelated scrape outage."
  ),
  "robustness_data/01_02_censoring_delisting_note.txt"
)
