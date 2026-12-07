library(tidyverse)
library(tidymodels)
library(survival)
library(glmnet)

# CONTEXT.md item 7: keep KNN as baseline, add a median/mode + missingness-
# indicator alternative, re-run the relevant ML + Cox steps, compare.
#
# The 12 variables KNN-imputed in the main pipeline (Table table:impute) are
# NOT part of MCA's input (MCA only uses brand + accessories + other >=10-
# level factors); they enter only as ordinary predictors in codes/setup_tuning.R's
# `combined_df`. So this check can reuse the existing data/mca.RData unchanged
# and only needs to rebuild the non-MCA general-characteristics columns.

IMPUTED_VARS <- c(
  "nyari_gumi_meret", "nyari_gumi_meret2", "nyari_gumi_meret3",
  "szallithato_szem_szama", "ajtok_szama", "hengerurtartalom",
  "henger_elrendezes", "hajtas", "sajat_tomeg", "teljes_tomeg",
  "uzemanyag", "csomagtarto"
)

message("loading data ", Sys.time())
load("data/cars_data.RData") # cars_data (pre-imputation), accessories_df, prices_df, last_price_df
load("data/cars_data_imputed.RData") # cars_data_imputed (KNN baseline), reused only for comparison
load("data/mca.RData") # mca_factor_df (unaffected by imputation choice)
load("data/setup.RData") # training_df (KNN), rec_prep, boost_rec, wf, boost_wf
load("data/boost_tree_tune.RData")
load("data/surv_raw_df.RData") # baseline surv_raw_df for the Cox-side comparison

mode_impute <- function(x) {
  tab <- table(x)
  names(tab)[which.max(tab)]
}

# --- Median/mode + missingness-indicator imputation ------------------------
cars_data_alt <- cars_data
missing_flags <- map_dfc(IMPUTED_VARS, ~ tibble(!!str_c(.x, "_was_missing") := as.integer(is.na(cars_data[[.x]]))))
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

cat("Missingness rates among imputed variables (population level):\n")
print(map_dbl(IMPUTED_VARS, ~ mean(is.na(cars_data[[.x]]))) %>% set_names(IMPUTED_VARS) %>% round(4))

# --- Rebuild the ML training frame with the alternative imputation ---------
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

price_change_df <- prices_df %>%
  group_by(id) %>%
  summarise(min_price = min(price, na.rm = TRUE), max_price = max(price, na.rm = TRUE), price_change = max_price / min_price)

df_alt <- combined_alt_df %>%
  anti_join(filter(price_change_df, price_change > 5) %>% select(id), by = "id") %>%
  filter(price <= 3e7 & price >= 3e5 & !is.na(fct_1)) %>%
  na.omit() %>%
  filter(allapot != "Other")

training_alt <- df_alt %>% filter(date < "2021-07-01")
holdout_alt <- df_alt %>% filter(date >= "2021-07-01") %>% slice_sample(n = 10000)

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

message("fitting alt-imputation model ", Sys.time())
model_alt <- parsnip::fit(wf_alt, juice(rec_prep_alt))
message("fit done ", Sys.time())

# Comparable KNN-baseline single-split fit (same architecture, same holdout
# logic, NOT the rolling-window scheme) so the imputation comparison isolates
# the imputation choice rather than the evaluation scheme.
holdout_knn <- df %>% filter(date >= "2021-07-01") %>% slice_sample(n = 10000)
wf_knn <- boost_wf %>% add_model(boost_tree_spec) %>% finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))
model_knn <- parsnip::fit(wf_knn, juice(rec_prep))

compute_metrics <- function(actual, pred) {
  tibble(
    rsq = 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2),
    rmse = sqrt(mean((actual - pred)^2)),
    mae = mean(abs(actual - pred))
  )
}

baked_holdout_alt <- bake(rec_prep_alt, holdout_alt)
pred_alt <- predict(model_alt, new_data = baked_holdout_alt)
metrics_alt <- compute_metrics(baked_holdout_alt$price, pred_alt$.pred) %>% mutate(imputation = "median/mode + missingness indicators")

baked_holdout_knn <- bake(rec_prep, holdout_knn)
pred_knn <- predict(model_knn, new_data = baked_holdout_knn)
metrics_knn <- compute_metrics(baked_holdout_knn$price, pred_knn$.pred) %>% mutate(imputation = "KNN (baseline)")

ml_comparison_df <- bind_rows(metrics_knn, metrics_alt) %>% select(imputation, rsq, rmse, mae)
print(ml_comparison_df)

# --- Cox-side comparison: refit price_diff using the alt-imputation model --
LOG_PRICE_MEAN <- mean(log(training_alt$price))
LOG_PRICE_SD <- sd(log(training_alt$price))

baked_df_alt <- bake(rec_prep_alt, df_alt)
pred_df_alt <- predict(model_alt, new_data = baked_df_alt)
fair_price_alt_df <- df_alt %>%
  select(id) %>%
  bind_cols(pred_df_alt) %>%
  transmute(id, fair_price_alt = exp(.pred * LOG_PRICE_SD + LOG_PRICE_MEAN))

surv_alt_df <- surv_raw_df %>%
  select(-fair_price, -price_diff) %>%
  inner_join(fair_price_alt_df, by = "id") %>%
  mutate(fair_price = fair_price_alt, price_diff = offer_price / fair_price, sold = TRUE) %>%
  select(-fair_price_alt) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")
select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, sum(.data$duration > 0)))
  x_cv <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>% recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv <- cv_df %>% transmute(time = duration, status = sold) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = sold) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

cox_terms_alt <- select_cox_terms(surv_alt_df)

fit_price_diff_hr <- function(.data, terms, label) {
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  design_df <- .data %>% filter(duration > 0) %>%
    select(all_of(terms), duration, sold) %>%
    mutate(across(where(is.numeric) & !any_of(c("duration", "sold")), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term == "price_diff") %>%
    transmute(imputation = label, n = fit$n, n_events = fit$nevent, hr_per_1sd = estimate, se = std.error, conf.low, conf.high, p.value)
}

cox_alt <- fit_price_diff_hr(surv_alt_df, cox_terms_alt, "median/mode + missingness indicators")

# KNN baseline Cox result, same spec/scale, on the existing surv_raw_df
surv_knn_df <- mutate(surv_raw_df, sold = TRUE) %>% mutate(across(where(is.factor), droplevels)) %>% drop_na()
cox_terms_knn <- select_cox_terms(surv_knn_df)
cox_knn <- fit_price_diff_hr(surv_knn_df, cox_terms_knn, "KNN (baseline)")

cox_comparison_df <- bind_rows(cox_knn, cox_alt)
print(cox_comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(ml_comparison_df, "robustness_data/07_imputation_ml_comparison.csv")
write_csv(cox_comparison_df, "robustness_data/07_imputation_cox_comparison.csv")

write_lines(
  c(
    "Imputation robustness -- note",
    "==============================",
    "Alternative imputation: median (numeric) / mode (categorical) for the 12 KNN-imputed",
    "variables (Table table:impute), plus one missingness-indicator dummy per variable.",
    "MCA is untouched (it does not use these variables), so only the price-prediction ML step",
    "and the downstream Cox price_diff are re-run; both use the already-tuned boost_tree",
    "hyperparameters (no re-tuning) to isolate the imputation effect.",
    "ML comparison uses a single pre-July-2021-train / post-July-2021-holdout split (not the",
    "63-chunk rolling scheme) for both imputations, for a clean head-to-head.",
    "Cox comparison refits price_diff = offer_price / (imputation-specific fair_price) on the",
    "sold population only (the unsold/censored population was not recomputed here to limit scope)."
  ),
  "robustness_data/07_imputation_note.txt"
)
