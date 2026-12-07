library(tidyverse)
library(tidymodels)
library(survival)
library(glmnet)
library(mice)

# 16_imputation_rightcensored.R
# ==============================
# Extends 07_imputation_robustness.R and 14_mice_imputation.R by running the
# imputation comparison under the right-censored baseline (C2), per the
# methodological decision to treat listings still active at the final
# observation date as right-censored rather than sold.
#
# Three right-censored Cox variants:
#   RC-I1 (KNN + right-censored)                 [= C2, included as reference]
#   RC-I2 (median/mode + missingness + right-censored)
#   RC-I3 (MICE, m=5, maxit=5 + right-censored)
#
# For each variant the SOLD population uses the imputation-specific fair prices
# (same logic as scripts 07/14). The CENSORED population (cars still active at
# the final scrape date) uses the KNN-based fair prices from the final rolling-
# subsample XGBoost chunk (same as C2 in 01_02), so the imputation comparison
# isolates the effect of imputation choice on the sold population.
#
# LASSO term selection is run once on the KNN right-censored df (RC-I1) and
# reused across variants, isolating the imputation effect.
#
# Side output: robustness_data/censored_pop_knn_df.rds — the KNN-priced
# censored population, reused by subsequent scripts (17_ensemble_rightcensored).

IMPUTED_VARS <- c(
  "nyari_gumi_meret", "nyari_gumi_meret2", "nyari_gumi_meret3",
  "szallithato_szem_szama", "ajtok_szama", "hengerurtartalom",
  "henger_elrendezes", "hajtas", "sajat_tomeg", "teljes_tomeg",
  "uzemanyag", "csomagtarto"
)

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

FINAL_OBSERVATION_DATE <- readRDS("robustness_data/00_final_observation_date.rds")

message("Loading data ", Sys.time())
load("data/cars_data.RData")           # cars_data, accessories_df, prices_df
load("data/cars_data_imputed.RData")   # last_price_df (KNN price data)
load("data/mca.RData")                 # mca_factor_df
load("data/setup.RData")               # training_df, rec_prep, boost_wf, df
load("data/boost_tree_tune.RData")     # boost_tree_tune, boost_tree_spec
load("data/surv_raw_df.RData")         # surv_raw_df (sold population, KNN fair prices)
load("data/fair_prices_df.RData")      # fair_prices_df (rolling XGBoost predictions)
load("data/unsold_cars.RData")         # cars_unsold_df, accessories_unsold_df, last_prices_unsold_df
message("Data loaded ", Sys.time())

LOG_PRICE_MEAN <- mean(log(training_df$price))
LOG_PRICE_SD   <- sd(log(training_df$price))

# price_change_df is needed for both I2 and I3 filtering
price_change_df <- prices_df %>%
  group_by(id) %>%
  summarise(
    min_price = min(price, na.rm = TRUE), max_price = max(price, na.rm = TRUE),
    price_change = max_price / min_price, .groups = "drop"
  )

# ---------------------------------------------------------------------------
# 1. Build the censored/active population with KNN fair prices (same as 01_02)
# ---------------------------------------------------------------------------
message("Building censored_pop_df (KNN) ", Sys.time())
unsold_chunk <- fair_prices_df %>% ungroup() %>% filter(m == max(m))
fair_price_unsold_knn_df <- bind_cols(unsold_chunk$id[[1]], unsold_chunk$fit[[1]]) %>%
  transmute(id, fair_price = exp(.pred * LOG_PRICE_SD + LOG_PRICE_MEAN))
rm(fair_prices_df, unsold_chunk); invisible(gc())

censored_pop_df <- last_prices_unsold_df %>%
  rename(date_start = start, date_end = end, offer_price = price) %>%
  inner_join(fair_price_unsold_knn_df, by = "id") %>%
  left_join(cars_unsold_df, by = "id") %>%
  left_join(accessories_unsold_df, by = "id") %>%
  mutate(
    duration   = as.numeric(date_end - date_start),
    price_diff = offer_price / fair_price,
    sold       = date_end < FINAL_OBSERVATION_DATE
  ) %>%
  drop_na(offer_price, fair_price)

cat("Censored population (KNN): n=", nrow(censored_pop_df),
    " genuinely right-censored=", sum(!censored_pop_df$sold), "\n")

saveRDS(censored_pop_df, "robustness_data/censored_pop_knn_df.rds")
message("Saved censored_pop_knn_df.rds ", Sys.time())
rm(fair_price_unsold_knn_df, cars_unsold_df, accessories_unsold_df, last_prices_unsold_df)
invisible(gc())

# ---------------------------------------------------------------------------
# 2. Shared helper functions
# ---------------------------------------------------------------------------
build_right_censored <- function(sold_df) {
  bind_rows(
    sold_df %>% mutate(across(where(is.factor), as.character)),
    censored_pop_df %>% mutate(across(where(is.factor), as.character))
  ) %>%
    mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
    mutate(across(where(is.factor), droplevels)) %>%
    drop_na()
}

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

fit_price_diff_hr <- function(.data, terms, label) {
  message("  Fitting Cox: ", label)
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  design_df <- .data %>% filter(duration > 0) %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(where(is.numeric) & !any_of(c("duration", "sold")), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  message("  OOS concordance: ", label, " ", Sys.time())
  conc_oos  <- oos_concordance_cox(.data, terms)
  ph        <- tryCatch(cox.zph(fit), error = function(e) NULL)
  ph_price  <- if (!is.null(ph)) ph$table["price_diff", "p"] else NA_real_
  ph_global <- if (!is.null(ph)) ph$table["GLOBAL",     "p"] else NA_real_
  broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term == "price_diff") %>%
    transmute(
      imputation  = label,
      n           = fit$n, n_events = fit$nevent,
      hr_per_1sd  = estimate, se = std.error,
      conf.low, conf.high, p.value,
      concordance = conc_oos,
      ph_pval     = ph_price,
      ph_global   = ph_global
    )
}

# ---------------------------------------------------------------------------
# 3. RC-I1: KNN + right-censored  (= C2, reference)
# ---------------------------------------------------------------------------
message("RC-I1 (KNN + right-censored) ", Sys.time())
rc_knn_df <- build_right_censored(mutate(surv_raw_df, sold = TRUE))
message("  n=", nrow(rc_knn_df))

message("Selecting shared LASSO terms from RC-I1...")
cox_terms <- select_cox_terms(rc_knn_df)
cat("Selected", length(cox_terms), "terms (reused for all imputation variants)\n")

result_i1 <- fit_price_diff_hr(rc_knn_df, cox_terms, "KNN (right-censored, = C2)")
rm(rc_knn_df); invisible(gc())

# ---------------------------------------------------------------------------
# 4. RC-I2: median/mode + missingness indicators + right-censored
# ---------------------------------------------------------------------------
message("RC-I2 (median/mode + right-censored) ", Sys.time())

mode_impute <- function(x) names(which.max(table(x)))

cars_data_alt <- cars_data
missing_flags <- map_dfc(
  IMPUTED_VARS,
  ~ tibble(!!str_c(.x, "_was_missing") := as.integer(is.na(cars_data[[.x]])))
)
cars_data_alt <- bind_cols(cars_data_alt, missing_flags)

for (v in IMPUTED_VARS) {
  x <- cars_data_alt[[v]]
  if (is.numeric(x)) {
    cars_data_alt[[v]][is.na(x)] <- median(x, na.rm = TRUE)
  } else {
    mode_val <- mode_impute(x)
    x_chr <- as.character(x)
    x_chr[is.na(x_chr)] <- mode_val
    cars_data_alt[[v]] <- factor(x_chr, levels = levels(as.factor(x)))
  }
}

combined_alt_df <- last_price_df %>%
  select(id, date = end, price) %>%
  arrange(desc(date)) %>%
  filter(!duplicated(id)) %>%
  left_join(
    select(cars_data_alt, id, where(~ is.numeric(.) | n_distinct(.) < 10) | ends_with("_was_missing")),
    by = "id"
  ) %>%
  filter(!is.na(kilometerora_allasa) & !is.na(price)) %>%
  left_join(mca_factor_df, by = "id")

df_alt <- combined_alt_df %>%
  anti_join(filter(price_change_df, price_change > 5) %>% select(id), by = "id") %>%
  filter(price <= 3e7 & price >= 3e5 & !is.na(fct_1)) %>%
  na.omit() %>%
  filter(allapot != "Other")

training_alt <- df_alt %>% filter(date < "2021-07-01")

rec_prep_alt <- recipe(price ~ ., data = training_alt) %>%
  step_log(all_outcomes()) %>%
  step_rm(id, date) %>%
  step_normalize(all_numeric()) %>%
  step_corr(all_numeric()) %>%
  step_zv(all_numeric()) %>%
  prep(retain = TRUE)

boost_rec_alt <- recipe(price ~ ., data = juice(rec_prep_alt)) %>%
  step_dummy(all_nominal(), one_hot = TRUE)

wf_alt <- workflow() %>%
  add_recipe(boost_rec_alt) %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))

message("  Fitting median/mode XGBoost ", Sys.time())
model_alt <- parsnip::fit(wf_alt, juice(rec_prep_alt))
message("  Done ", Sys.time())

LOG_PRICE_MEAN_ALT <- mean(log(training_alt$price))
LOG_PRICE_SD_ALT   <- sd(log(training_alt$price))

baked_df_alt    <- bake(rec_prep_alt, df_alt)
pred_df_alt     <- predict(model_alt, new_data = baked_df_alt)
fair_price_alt_df <- df_alt %>%
  select(id) %>%
  bind_cols(pred_df_alt) %>%
  transmute(id, fair_price_alt = exp(.pred * LOG_PRICE_SD_ALT + LOG_PRICE_MEAN_ALT))

surv_alt_sold_df <- surv_raw_df %>%
  select(-fair_price, -price_diff) %>%
  inner_join(fair_price_alt_df, by = "id") %>%
  mutate(fair_price = fair_price_alt, price_diff = offer_price / fair_price, sold = TRUE) %>%
  select(-fair_price_alt)

rm(cars_data_alt, combined_alt_df, df_alt, training_alt, rec_prep_alt, boost_rec_alt,
   wf_alt, model_alt, baked_df_alt, pred_df_alt, fair_price_alt_df, missing_flags)
invisible(gc())

rc_alt_df <- build_right_censored(surv_alt_sold_df)
message("  n=", nrow(rc_alt_df))
rm(surv_alt_sold_df); invisible(gc())

result_i2 <- fit_price_diff_hr(rc_alt_df, cox_terms, "median/mode + missingness (right-censored)")
rm(rc_alt_df); invisible(gc())

# ---------------------------------------------------------------------------
# 5. RC-I3: MICE (m=5, maxit=5) + right-censored
# ---------------------------------------------------------------------------
message("RC-I3 (MICE + right-censored) ", Sys.time())

mice_input <- cars_data %>% select(id, all_of(IMPUTED_VARS))
message("  Running MICE (m=5, maxit=5) on ", nrow(mice_input), " rows ", Sys.time())
mice_fit <- mice(
  mice_input %>% select(-id),
  m = 5, maxit = 5, printFlag = FALSE, seed = 123
)
mice_completed <- complete(mice_fit, action = 1) %>%
  bind_cols(id = cars_data$id) %>%
  select(id, everything())
message("  MICE done ", Sys.time())
rm(mice_fit, mice_input); invisible(gc())

cars_data_mice <- cars_data %>%
  select(-any_of(IMPUTED_VARS)) %>%
  left_join(mice_completed, by = "id")
rm(mice_completed); invisible(gc())

combined_mice_df <- last_price_df %>%
  select(id, date = end, price) %>%
  arrange(desc(date)) %>%
  filter(!duplicated(id)) %>%
  left_join(
    dplyr::select(cars_data_mice, id, where(~ is.numeric(.) | n_distinct(.) < 10)),
    by = "id"
  ) %>%
  filter(!is.na(kilometerora_allasa) & !is.na(price)) %>%
  left_join(mca_factor_df, by = "id")

df_mice <- combined_mice_df %>%
  anti_join(filter(price_change_df, price_change > 5) %>% select(id), by = "id") %>%
  filter(price <= 3e7 & price >= 3e5 & !is.na(fct_1)) %>%
  na.omit() %>%
  filter(allapot != "Other")
rm(combined_mice_df, cars_data_mice); invisible(gc())

training_mice <- df_mice %>% filter(date < "2021-07-01")

rec_prep_mice <- recipe(price ~ ., data = training_mice) %>%
  step_log(all_outcomes()) %>%
  step_rm(id, date) %>%
  step_normalize(all_numeric()) %>%
  step_corr(all_numeric()) %>%
  step_zv(all_numeric()) %>%
  prep(retain = TRUE)

boost_rec_mice <- recipe(price ~ ., data = juice(rec_prep_mice)) %>%
  step_dummy(all_nominal(), one_hot = TRUE)

wf_mice <- workflow() %>%
  add_recipe(boost_rec_mice) %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))

message("  Fitting MICE XGBoost ", Sys.time())
model_mice <- parsnip::fit(wf_mice, juice(rec_prep_mice))
message("  Done ", Sys.time())

LOG_PRICE_MEAN_MICE <- mean(log(training_mice$price))
LOG_PRICE_SD_MICE   <- sd(log(training_mice$price))

baked_df_mice   <- bake(rec_prep_mice, df_mice)
pred_df_mice    <- predict(model_mice, new_data = baked_df_mice)
fair_price_mice_df <- df_mice %>%
  select(id) %>%
  bind_cols(pred_df_mice) %>%
  transmute(id, fair_price_mice = exp(.pred * LOG_PRICE_SD_MICE + LOG_PRICE_MEAN_MICE))

surv_mice_sold_df <- surv_raw_df %>%
  select(-fair_price, -price_diff) %>%
  inner_join(fair_price_mice_df, by = "id") %>%
  mutate(fair_price = fair_price_mice, price_diff = offer_price / fair_price, sold = TRUE) %>%
  select(-fair_price_mice)

rm(df_mice, training_mice, rec_prep_mice, boost_rec_mice, wf_mice, model_mice,
   baked_df_mice, pred_df_mice, fair_price_mice_df); invisible(gc())

rc_mice_df <- build_right_censored(surv_mice_sold_df)
message("  n=", nrow(rc_mice_df))
rm(surv_mice_sold_df); invisible(gc())

result_i3 <- fit_price_diff_hr(rc_mice_df, cox_terms, "MICE m=5 (right-censored)")
rm(rc_mice_df); invisible(gc())

# ---------------------------------------------------------------------------
# 6. Save results
# ---------------------------------------------------------------------------
comparison_df <- bind_rows(result_i1, result_i2, result_i3)
print(comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, "robustness_data/16_imputation_rightcensored.csv")

write_lines(
  c(
    "Imputation robustness (right-censored baseline) -- note",
    "=========================================================",
    "RC-I1 = KNN imputation + right-censored, i.e. identical to C2.",
    "  Included as a reference to verify the right-censored construction.",
    "RC-I2 = median (numeric) / mode (categorical) + missingness indicators + right-censored.",
    "  Same logic as 07_imputation_robustness.R but with the right-censored baseline.",
    "RC-I3 = MICE (m=5, maxit=5, seed=123, first completed dataset) + right-censored.",
    "  Same logic as 14_mice_imputation.R but with the right-censored baseline.",
    "",
    "SOLD population: imputation-specific fair prices (rebuilt from raw cars_data).",
    "CENSORED population: KNN fair prices from the final rolling-subsample XGBoost",
    "  chunk (same as 01_02_censoring_and_delisting.R, C2 scenario).",
    "LASSO term selection: run once on RC-I1, reused across all variants to isolate",
    "  the imputation effect rather than term-selection randomness.",
    "ML R2 metrics: not re-evaluated here; see 07_imputation_ml_comparison.csv and",
    "  14_mice_imputation_ml_comparison.csv for the holdout R2 by imputation method."
  ),
  "robustness_data/16_imputation_rightcensored_note.txt"
)

message("Saved robustness_data/16_imputation_rightcensored.csv")
message("Done ", Sys.time())
