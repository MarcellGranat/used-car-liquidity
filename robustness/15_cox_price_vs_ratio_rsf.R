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
# RSF pseudo-HR: RSF does not assume proportional hazards so there is no single
# constant HR. We compute a partial-dependence pseudo-HR:
#   1. Fit RSF on a 50k subsample (write.forest=TRUE).
#   2. At the median event time t*, predict cumulative hazard H(t*) for every
#      observation under (a) observed price_var and (b) price_var + 1 SD.
#   3. pseudo-HR = exp(mean_i[ log H_shifted(t*) - log H_obs(t*) ])
# This is the average multiplicative change in instantaneous hazard per 1-SD
# increase in the price variable, averaged across the covariate distribution.
# It is comparable to the Cox per-1-SD HR but is a marginal average, not a
# proportionality constant.

message("Loading data ", Sys.time())
load("data/surv_raw_df.RData")
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")
message("Data loaded ", Sys.time())

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

# Right-censored baseline (C2): sold population + censored population.
# Consistent with the methodological decision that C2 is the base specification.
baseline_df <- bind_rows(
  mutate(surv_raw_df, sold = TRUE) %>% mutate(across(where(is.factor), as.character)),
  censored_pop_df %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
message("baseline_df (right-censored) n=", nrow(baseline_df))
rm(censored_pop_df); invisible(gc())

oos_concordance_cox <- function(.data, terms, k = 5L, seed = 123L) {
  set.seed(seed)
  df    <- .data %>% filter(duration > 0)
  n     <- nrow(df)
  folds <- sample(rep(seq_len(k), length.out = n))
  num_t <- df %>% dplyr::select(all_of(terms)) %>% dplyr::select(where(is.numeric)) %>% names()
  oof_lp <- numeric(n)
  for (fold in seq_len(k)) {
    tr <- df[folds != fold, ]
    te <- df[folds == fold, ]
    ctrs <- setNames(sapply(num_t, function(v) mean(tr[[v]], na.rm = TRUE)), num_t)
    sds  <- setNames(sapply(num_t, function(v) sd(tr[[v]],   na.rm = TRUE)), num_t)
    tr_d <- tr %>% dplyr::select(all_of(terms), duration, sold)
    te_d <- te %>% dplyr::select(all_of(terms), duration, sold)
    for (v in num_t) { tr_d[[v]] <- (tr_d[[v]] - ctrs[[v]]) / sds[[v]]; te_d[[v]] <- (te_d[[v]] - ctrs[[v]]) / sds[[v]] }
    oof_lp[folds == fold] <- predict(coxph(Surv(duration, sold) ~ ., data = tr_d), newdata = te_d, type = "lp")
  }
  concordance(Surv(df$duration, df$sold) ~ oof_lp)$concordance
}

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

fit_cox <- function(.data, terms, price_var, label, k = 5L) {
  message("  Fitting Cox (full data): ", label)
  numeric_terms <- .data %>% dplyr::select(all_of(terms)) %>% dplyr::select(where(is.numeric)) %>% names()
  design_df <- .data %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  hr_row <- broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>% filter(term == price_var)

  # k-fold OOF concordance on full data (consistent with all other scripts)
  message("    OOS concordance (k=", k, ", n=", nrow(.data), ") ", Sys.time())
  conc_cv <- oos_concordance_cox(.data, terms, k = k)

  ph        <- tryCatch(cox.zph(fit), error = function(e) NULL)
  ph_price  <- if (!is.null(ph)) ph$table["price_diff", "p"] else NA_real_
  ph_global <- if (!is.null(ph)) ph$table["GLOBAL",     "p"] else NA_real_
  tibble(
    model          = "Cox (coxph)",
    price_var      = price_var,
    label          = label,
    n              = fit$n,
    n_events       = fit$nevent,
    n_terms        = length(terms),
    concordance    = round(fit$concordance["concordance"], 4),
    concordance_cv = round(conc_cv, 4),
    hr             = if (nrow(hr_row) == 1) hr_row$estimate   else NA_real_,
    hr_conf_low    = if (nrow(hr_row) == 1) hr_row$conf.low   else NA_real_,
    hr_conf_high   = if (nrow(hr_row) == 1) hr_row$conf.high  else NA_real_,
    hr_pvalue      = if (nrow(hr_row) == 1) hr_row$p.value    else NA_real_,
    vi_price_var   = NA_real_,
    ph_pval        = ph_price,
    ph_global      = ph_global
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
    data         = design_df,
    num.trees    = num_trees,
    importance   = "permutation",
    splitrule    = "logrank",
    write.forest = TRUE,   # needed for predict() to compute pseudo-HR
    verbose      = FALSE
  )

  # --- Partial-dependence pseudo-HR ------------------------------------------
  # Shift price_var by +1 SD; compare cumulative hazard at median event time.
  price_sd  <- sd(design_df[[price_var]], na.rm = TRUE)
  t_med     <- median(design_df$duration[design_df$sold == TRUE])
  t_med_idx <- which.min(abs(rsf$unique.death.times - t_med))

  chf_obs <- predict(rsf, data = design_df)$chf[, t_med_idx]

  design_shifted <- design_df
  design_shifted[[price_var]] <- design_shifted[[price_var]] + price_sd
  chf_shifted <- predict(rsf, data = design_shifted)$chf[, t_med_idx]

  eps           <- 1e-10   # guard against log(0)
  pseudo_log_hr <- mean(log(chf_shifted + eps) - log(chf_obs + eps), na.rm = TRUE)
  pseudo_hr     <- exp(pseudo_log_hr)
  message("    pseudo-HR (partial dep., +1 SD): ", round(pseudo_hr, 4))

  vi_val       <- if (price_var %in% names(rsf$variable.importance))
    rsf$variable.importance[[price_var]] else NA_real_
  n_events_val <- sum(design_df$sold, na.rm = TRUE)

  tibble(
    model          = sprintf("RSF (ranger, logrank, %d trees, n=%d)", num_trees, nrow(design_df)),
    price_var      = price_var,
    label          = label,
    n              = nrow(design_df),
    n_events       = n_events_val,
    n_terms        = length(terms),
    concordance    = round(1 - rsf$prediction.error, 4),
    concordance_cv = round(1 - rsf$prediction.error, 4),  # OOB is already cross-validated
    hr             = round(pseudo_hr, 4),   # partial-dependence pseudo-HR
    hr_conf_low    = NA_real_,
    hr_conf_high   = NA_real_,
    hr_pvalue      = NA_real_,
    vi_price_var   = vi_val,
    ph_pval        = NA_real_,   # PH assumption not applicable to RSF
    ph_global      = NA_real_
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
    "For RSF: hr column contains the partial-dependence pseudo-HR (see header comment).",
    "RSF does not assume proportional hazards, so this pseudo-HR is a marginal average",
    "at the median event time, not a proportionality constant. It is comparable in",
    "direction and magnitude to the Cox HR but should be interpreted as an average",
    "effect rather than a constant multiplicative shift in hazard.",
    "vi_price_var = permutation importance of the price variable.",
    "",
    "Interpretation: if (A) concordance > (B), the ML ratio improves discriminability.",
    "If (C)/(D) pseudo-HR direction matches (A)/(B), Cox and RSF agree on the sign",
    "of the price effect. Concordance comparison shows whether RSF gains from",
    "relaxing the proportional hazards assumption."
  ),
  "robustness_data/15_cox_price_vs_ratio_rsf_note.txt"
)

message("Done ", Sys.time())
