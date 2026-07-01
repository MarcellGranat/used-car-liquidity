library(tidyverse)
library(survival)
library(glmnet)
library(ranger)

# Four-way comparison of survival modelling approaches for the price variable:
#
#   (A) Cox with price_diff = offer_price / fair_price   [published baseline]
#   (B) Cox with offer_price only (no ML fair-price ratio)
#   (C) Random Survival Forest (RSF via ranger) with price_diff
#   (D) RSF with offer_price only
#
# (A) vs (B): does computing the ML fair-price ratio add discriminability over
#   the raw asking price alone?
# (C) vs (D): same question but under a non-parametric survival model.
# (A) vs (C) / (B) vs (D): does Cox vs RSF matter when using the same price var?
#
# RSF does not produce a hazard ratio; we report Harrell's C (OOB concordance)
# and permutation importance for the price variable.

message("Loading data ", Sys.time())
load("data/surv_raw_df.RData")
message("Data loaded ", Sys.time())

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

baseline_df <- mutate(surv_raw_df, sold = TRUE) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
message("baseline_df n=", nrow(baseline_df))

# Helper: LASSO term selection (same as published pipeline)
select_cox_terms <- function(.data, exclude_vars = character(0), seed = 123, n_cv = 1e4) {
  set.seed(seed)
  feat_cols <- setdiff(names(.data), c(NON_PREDICTOR_COLS, exclude_vars))
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv <- cv_df %>% dplyr::select(all_of(feat_cols)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv <- cv_df %>% transmute(time = duration, status = sold) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% dplyr::select(all_of(feat_cols))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = sold) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

fit_cox <- function(.data, terms, price_var, label) {
  message("  Fitting Cox: ", label)
  numeric_terms <- .data %>% dplyr::select(all_of(terms)) %>% dplyr::select(where(is.numeric)) %>% names()
  design_df <- .data %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  hr_row <- broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>% filter(term == price_var)
  tibble(
    model       = "Cox (coxph)",
    price_var   = price_var,
    label       = label,
    n           = fit$n,
    n_events    = fit$nevent,
    n_terms     = length(terms),
    concordance = round(fit$concordance["concordance"], 4),
    hr          = if (nrow(hr_row) == 1) hr_row$estimate   else NA_real_,
    hr_conf_low = if (nrow(hr_row) == 1) hr_row$conf.low   else NA_real_,
    hr_conf_high= if (nrow(hr_row) == 1) hr_row$conf.high  else NA_real_,
    hr_pvalue   = if (nrow(hr_row) == 1) hr_row$p.value    else NA_real_,
    vi_price_var = NA_real_
  )
}

fit_rsf <- function(.data, terms, price_var, label, num_trees = 50, n_sample = 5e4) {
  message("  Fitting RSF: ", label)
  design_df <- .data %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(where(is.factor), droplevels))
  set.seed(123)
  if (nrow(design_df) > n_sample) design_df <- slice_sample(design_df, n = n_sample)
  message("    n=", nrow(design_df), " trees=", num_trees)
  rsf <- ranger(
    Surv(duration, sold) ~ .,
    data        = design_df,
    num.trees   = num_trees,
    importance  = "permutation",
    splitrule   = "logrank",
    write.forest = FALSE,
    verbose     = FALSE
  )
  vi_val <- if (price_var %in% names(rsf$variable.importance)) {
    rsf$variable.importance[[price_var]]
  } else NA_real_
  n_events_val <- sum(design_df$sold, na.rm = TRUE)
  tibble(
    model        = sprintf("RSF (ranger, logrank, %d trees, n=%d)", num_trees, nrow(design_df)),
    price_var    = price_var,
    label        = label,
    n            = nrow(design_df),
    n_events     = n_events_val,
    n_terms      = length(terms),
    concordance  = round(1 - rsf$prediction.error, 4),
    hr           = NA_real_,
    hr_conf_low  = NA_real_,
    hr_conf_high = NA_real_,
    hr_pvalue    = NA_real_,
    vi_price_var = vi_val
  )
}

# --- (A) Cox with price_diff -------------------------------------------------
message("Scenario A: Cox + price_diff")
terms_a <- select_cox_terms(baseline_df)
result_a <- fit_cox(baseline_df, terms_a, "price_diff", "Cox with price_diff (baseline)")

# --- (B) Cox with offer_price only (exclude price_diff) ----------------------
message("Scenario B: Cox + offer_price (no ratio)")
# price_diff is excluded from candidate features; offer_price is still in the data
terms_b <- select_cox_terms(baseline_df, exclude_vars = "price_diff")
# Force offer_price in if LASSO dropped it (price_diff excluded => its role must
# be carried by offer_price)
if (!"offer_price" %in% terms_b) terms_b <- c(terms_b, "offer_price")
result_b <- fit_cox(baseline_df, terms_b, "offer_price", "Cox with offer_price only (no ratio)")

# --- (C) RSF with price_diff -------------------------------------------------
message("Scenario C: RSF + price_diff")
result_c <- fit_rsf(baseline_df, terms_a, "price_diff", "RSF with price_diff")

# --- (D) RSF with offer_price only -------------------------------------------
message("Scenario D: RSF + offer_price (no ratio)")
result_d <- fit_rsf(baseline_df, terms_b, "offer_price", "RSF with offer_price only")

comparison_df <- bind_rows(result_a, result_b, result_c, result_d) %>%
  dplyr::select(model, price_var, label, n, n_events, n_terms, concordance,
                hr, hr_conf_low, hr_conf_high, hr_pvalue, vi_price_var)

print(comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, "robustness_data/15_cox_price_vs_ratio_rsf.csv")

write_lines(
  c(
    "Cox vs RSF / price_diff vs offer_price -- note",
    "================================================",
    "Four scenarios testing two binary choices:",
    "  1. Survival model: Cox (proportional hazards) vs RSF (random survival forest, ranger)",
    "  2. Price variable: price_diff = offer_price/fair_price (ML ratio) vs raw offer_price",
    "",
    "(A) Cox + price_diff: published baseline. LASSO term selection, unregularized coxph() refit.",
    "(B) Cox + offer_price: price_diff excluded from LASSO candidates; offer_price forced in.",
    "    Tests whether the ML fair-price ratio adds information over raw asking price in Cox.",
    "(C) RSF + price_diff: same LASSO-selected features as (A), ranger with logrank split rule,",
    "    500 trees, OOB concordance = 1 - prediction.error.",
    "(D) RSF + offer_price: same features as (B), ranger setup identical to (C).",
    "    Tests whether the ratio adds information in a non-parametric model.",
    "",
    "For RSF: no hazard ratio is reported (non-parametric model). Concordance (Harrell's C)",
    "and permutation variable importance for the price variable are reported instead.",
    "Higher vi_price_var = stronger effect of the price variable on survival discrimination.",
    "",
    "Interpretation: if (A) concordance > (B) concordance, the ML ratio improves",
    "discriminability in Cox. If (C) concordance > (A), RSF captures non-linearities",
    "missed by Cox. If HR_A and HR_B are directionally consistent, the raw price",
    "carries the same directional signal as the ratio."
  ),
  "robustness_data/15_cox_price_vs_ratio_rsf_note.txt"
)

message("Done ", Sys.time())
