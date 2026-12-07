library(tidyverse)
library(tidymodels)
library(survival)
library(glmnet)
library(mice)

# Extension of robustness/07_imputation_robustness.R: adds MICE (Multiple
# Imputation by Chained Equations) as a third imputation strategy alongside
# the published KNN baseline and the median/mode + missingness-indicator
# alternative. MICE is compared on both ML price prediction R2 and Cox
# price_diff HR, using the same pre-July-2021 train / holdout evaluation
# as 07 for a clean head-to-head.

IMPUTED_VARS <- c(
  "nyari_gumi_meret", "nyari_gumi_meret2", "nyari_gumi_meret3",
  "szallithato_szem_szama", "ajtok_szama", "hengerurtartalom",
  "henger_elrendezes", "hajtas", "sajat_tomeg", "teljes_tomeg",
  "uzemanyag", "csomagtarto"
)

message("Loading data ", Sys.time())
load("data/cars_data.RData")          # cars_data (pre-imputation)
load("data/mca.RData")                # mca_factor_df
load("data/setup.RData")              # rec_prep, boost_rec, wf, boost_wf, training_df, df
load("data/boost_tree_tune.RData")    # boost_tree_tune, boost_tree_spec
load("data/surv_raw_df.RData")        # surv_raw_df
message("Data loaded ", Sys.time())

# --- MICE imputation ---------------------------------------------------------
# Use only the 12 imputed variables to keep the mice model tractable.
mice_input <- cars_data %>% select(id, all_of(IMPUTED_VARS))
message("Running MICE (m=5, maxit=5) on ", nrow(mice_input), " rows x ", length(IMPUTED_VARS), " vars ", Sys.time())
mice_fit <- mice(
  mice_input %>% select(-id),
  m     = 5,    # 5 imputed datasets (standard default)
  maxit = 5,    # 5 iterations
  printFlag = FALSE,
  seed  = 123
)
# Use the first completed dataset for a single-model comparison (equivalent
# to using one imputed draw; averaging across m=5 would improve estimates
# but is not needed for a directional robustness comparison).
mice_completed <- complete(mice_fit, action = 1) %>%
  bind_cols(id = cars_data$id) %>%
  select(id, everything())
message("MICE done ", Sys.time())

# Rebuild the cars_data_mice frame with the MICE-completed columns replacing
# the original (missing) ones.
cars_data_mice <- cars_data %>%
  select(-any_of(IMPUTED_VARS)) %>%
  left_join(mice_completed, by = "id")

# --- Rebuild the ML training frame with MICE imputation ----------------------
load("data/cars_data_imputed.RData")   # last_price_df, accessories_df, prices_df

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

price_change_df <- prices_df %>%
  group_by(id) %>%
  summarise(min_price = min(price, na.rm = TRUE), max_price = max(price, na.rm = TRUE),
            price_change = max_price / min_price, .groups = "drop")

df_mice <- combined_mice_df %>%
  anti_join(filter(price_change_df, price_change > 5) %>% select(id), by = "id") %>%
  filter(price <= 3e7 & price >= 3e5 & !is.na(fct_1)) %>%
  na.omit() %>%
  filter(allapot != "Other")

training_mice <- df_mice %>% filter(date < "2021-07-01")
holdout_mice  <- df_mice %>% filter(date >= "2021-07-01") %>% slice_sample(n = 10000)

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

message("Fitting MICE-imputed model ", Sys.time())
model_mice <- parsnip::fit(wf_mice, juice(rec_prep_mice))
message("Fit done ", Sys.time())

compute_metrics <- function(actual, pred) {
  tibble(
    rsq  = 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2),
    rmse = sqrt(mean((actual - pred)^2)),
    mae  = mean(abs(actual - pred))
  )
}

# --- KNN baseline (same as 07): single-split holdout -------------------------
holdout_knn <- df %>% filter(date >= "2021-07-01") %>% slice_sample(n = 10000)
wf_knn <- boost_wf %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))
model_knn <- parsnip::fit(wf_knn, juice(rec_prep))

# --- ML metrics comparison ---------------------------------------------------
baked_holdout_knn   <- bake(rec_prep, holdout_knn)
baked_holdout_mice  <- bake(rec_prep_mice, holdout_mice)
pred_knn  <- predict(model_knn,  new_data = baked_holdout_knn)
pred_mice <- predict(model_mice, new_data = baked_holdout_mice)

ml_comparison_df <- bind_rows(
  compute_metrics(baked_holdout_knn$price,  pred_knn$.pred)  %>% mutate(imputation = "KNN (baseline)"),
  compute_metrics(baked_holdout_mice$price, pred_mice$.pred) %>% mutate(imputation = "MICE (m=5, maxit=5)")
) %>% select(imputation, rsq, rmse, mae)
print(ml_comparison_df)

# --- Cox-side comparison: refit price_diff using MICE-imputed fair price -----
LOG_PRICE_MEAN_MICE <- mean(log(training_mice$price))
LOG_PRICE_SD_MICE   <- sd(log(training_mice$price))

baked_df_mice  <- bake(rec_prep_mice, df_mice)
pred_df_mice   <- predict(model_mice, new_data = baked_df_mice)
fair_price_mice_df <- df_mice %>%
  select(id) %>%
  bind_cols(pred_df_mice) %>%
  transmute(id, fair_price_mice = exp(.pred * LOG_PRICE_SD_MICE + LOG_PRICE_MEAN_MICE))

surv_mice_df <- surv_raw_df %>%
  select(-fair_price, -price_diff) %>%
  inner_join(fair_price_mice_df, by = "id") %>%
  mutate(fair_price = fair_price_mice, price_diff = offer_price / fair_price, sold = TRUE) %>%
  select(-fair_price_mice) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv <- cv_df %>% transmute(time = duration, status = sold) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = sold) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

fit_price_diff_hr <- function(.data, terms, label) {
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  design_df <- .data %>% filter(duration > 0) %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(where(is.numeric) & !any_of(c("duration", "sold")), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term == "price_diff") %>%
    transmute(imputation = label, n = fit$n, n_events = fit$nevent,
              hr_per_1sd = estimate, se = std.error, conf.low, conf.high, p.value)
}

message("Selecting MICE Cox terms ", Sys.time())
cox_terms_mice <- select_cox_terms(surv_mice_df)
cox_mice <- fit_price_diff_hr(surv_mice_df, cox_terms_mice, "MICE (m=5, maxit=5)")

message("Selecting KNN Cox terms ", Sys.time())
surv_knn_df <- mutate(surv_raw_df, sold = TRUE) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
cox_terms_knn <- select_cox_terms(surv_knn_df)
cox_knn <- fit_price_diff_hr(surv_knn_df, cox_terms_knn, "KNN (baseline)")

cox_comparison_df <- bind_rows(cox_knn, cox_mice)
print(cox_comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(ml_comparison_df,  "robustness_data/14_mice_imputation_ml_comparison.csv")
write_csv(cox_comparison_df, "robustness_data/14_mice_imputation_cox_comparison.csv")

write_lines(
  c(
    "MICE imputation robustness -- note",
    "====================================",
    "MICE: Multiple Imputation by Chained Equations (mice package), m=5 imputed",
    "datasets, maxit=5 iterations, seed=123. Comparison uses the first completed",
    "dataset (action=1) -- equivalent to a single imputed draw, directionally",
    "valid for a robustness comparison.",
    "The 12 imputed variables are: nyari_gumi_meret{1-3}, szallithato_szem_szama,",
    "ajtok_szama, hengerurtartalom, henger_elrendezes, hajtas, sajat_tomeg,",
    "teljes_tomeg, uzemanyag, csomagtarto.",
    "",
    "ML comparison: pre-July-2021 train, 10k-row holdout (same as 07_imputation).",
    "Cox comparison: LASSO term selection + unregularized coxph() refit, numeric",
    "covariates standardized. See also 07_imputation_robustness.R for KNN vs",
    "median/mode + missingness indicators."
  ),
  "robustness_data/14_mice_imputation_note.txt"
)

message("Done ", Sys.time())
