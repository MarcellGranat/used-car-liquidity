library(tidyverse)
library(survival)
library(glmnet)

# CONTEXT.md robustness extension: does the definition of "time-to-sale"
# affect the Cox model?
#
# The main pipeline uses calendar duration = date_end - date_start. An
# alternative is "available duration" = number of days the listing actually
# appeared in the daily scrape (n_obs from 00_id_summary.rds). For cars with
# repost gaps, available_duration < calendar_duration. This check refits the
# published Cox model under both definitions and compares price_diff HR and
# concordance.
#
# Updated to use the right-censored baseline (C2) rather than the sold-only
# (C1) assumption, per the methodological decision that C2 is more reasonable.
# Censored population loaded from censored_pop_knn_df.rds (built by script 16).

message("Loading data ", Sys.time())
load("data/surv_raw_df.RData")                          # surv_raw_df
id_summary <- readRDS("robustness_data/00_id_summary.rds")
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")
message("Data loaded ", Sys.time())

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv <- cv_df %>%
    transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y <- .data %>% filter(duration > 0) %>%
    transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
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

fit_cox_scenario <- function(.data, label) {
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  .data <- .data %>% filter(duration > 0)
  message("  Selecting terms for: ", label)
  terms <- select_cox_terms(.data)
  message("  n_terms=", length(terms))
  numeric_terms <- .data %>% select(all_of(terms)) %>% select(where(is.numeric)) %>% names()
  design_df <- .data %>%
    select(all_of(terms), duration, sold) %>%
    mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  message("  OOS concordance: ", label, " ", Sys.time())
  conc_oos  <- oos_concordance_cox(.data, terms)
  ph        <- tryCatch(cox.zph(fit), error = function(e) NULL)
  ph_price  <- if (!is.null(ph)) ph$table["price_diff", "p"] else NA_real_
  ph_global <- if (!is.null(ph)) ph$table["GLOBAL",     "p"] else NA_real_
  hr_row <- broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term == "price_diff")
  tibble(
    scenario      = label,
    n             = fit$n,
    n_events      = fit$nevent,
    n_terms       = length(terms),
    concordance   = round(conc_oos, 4),
    hr_price_diff = if (nrow(hr_row) == 1) hr_row$estimate else NA_real_,
    hr_conf_low   = if (nrow(hr_row) == 1) hr_row$conf.low else NA_real_,
    hr_conf_high  = if (nrow(hr_row) == 1) hr_row$conf.high else NA_real_,
    hr_pvalue     = if (nrow(hr_row) == 1) hr_row$p.value else NA_real_,
    ph_pval       = ph_price,
    ph_global     = ph_global
  )
}

# --- Build right-censored baseline (calendar duration) ----------------------
sold_df <- mutate(surv_raw_df, sold = TRUE) %>%
  mutate(across(where(is.factor), as.character))

baseline_df <- bind_rows(
  sold_df,
  censored_pop_df %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
message("Scenario A (calendar, right-censored): n=", nrow(baseline_df))

# --- Scenario B: available duration (count of scrape days present) ----------
# For censored cars n_obs comes from id_summary (covers all cars in the panel).
available_df <- baseline_df %>%
  left_join(id_summary %>% select(id, n_obs), by = "id") %>%
  filter(!is.na(n_obs), n_obs > 0) %>%
  mutate(duration = n_obs) %>%
  select(-n_obs)
message("Scenario B (available, right-censored): n=", nrow(available_df))

cat("\nDifference between calendar and available duration (right-censored baseline):\n")
diff_df <- baseline_df %>%
  left_join(id_summary %>% select(id, n_obs), by = "id") %>%
  filter(!is.na(n_obs)) %>%
  transmute(
    calendar_duration  = duration,
    available_duration = n_obs,
    diff               = duration - n_obs
  )
print(summary(diff_df$diff))
cat("Cars with gap > 7 days:", sum(diff_df$diff > 7, na.rm = TRUE), "\n")

message("Fitting Cox models...")
result_a <- fit_cox_scenario(baseline_df, "calendar duration (right-censored)")
result_b <- fit_cox_scenario(available_df, "available duration (n_obs, right-censored)")

comparison_df <- bind_rows(result_a, result_b)
print(comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, "robustness_data/12_duration_definition_comparison.csv")

write_lines(
  c(
    "Duration definition robustness -- note",
    "========================================",
    "Both scenarios now use the right-censored baseline (C2): listings still",
    "active at the final observation date are right-censored (sold=FALSE) rather",
    "than treated as sold. Censored population from censored_pop_knn_df.rds.",
    "",
    "Calendar duration (D1): as.numeric(date_end - date_start).",
    "Available duration (D2): n_obs -- count of daily scrape snapshots present.",
    "  For cars with repost gaps, n_obs < calendar_duration.",
    "  For censored cars n_obs comes from id_summary (00_id_summary.rds).",
    "",
    "LASSO term selection, numeric covariate standardization, unregularized",
    "coxph() refit -- same pipeline as the published Cox model.",
    "",
    "Interpretation: if HR and concordance are stable across the two duration",
    "definitions, the main findings are robust to how listing exposure is measured."
  ),
  "robustness_data/12_duration_definition_note.txt"
)

message("Done ", Sys.time())
