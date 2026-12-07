library(tidyverse)
library(tidymodels)
library(survival)
library(glmnet)

# CONTEXT.md item 10: interpretation-only helper.
#   simulate_survival_by_offer_price(vehicle_features, candidate_offer_prices)
# Given a vehicle's characteristics and a set of candidate offer prices it
# could be listed at, predicts the ML fair-price benchmark, derives
# price_to_value for each candidate, and reads off the published Cox model's
# predicted survival curve / median time-to-sale at each candidate price.
# Not a replacement for the main model -- both models below are fit once
# with the published architecture/hyperparameters (no re-tuning), and the
# function below is a thin read-only wrapper around them.

message("loading data ", Sys.time())
load("data/setup.RData") # df, training_df, rec_prep, boost_rec, wf, boost_wf
load("data/boost_tree_tune.RData")
load("data/surv_raw_df.RData") # surv_raw_df, total_surv_df
message("data loaded ", Sys.time())

LOG_PRICE_MEAN <- mean(log(training_df$price))
LOG_PRICE_SD <- sd(log(training_df$price))

# --- (A) Price-benchmark ML model: single global boost_tree fit (published
# hyperparameters), reused for every call -- same architecture as the
# rolling-subsample's per-chunk models, just fit once for ad hoc lookups. ---
wf_price <- boost_wf %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))

message("fitting price-benchmark model ", Sys.time())
price_model <- parsnip::fit(wf_price, juice(rec_prep))
message("price model fit ", Sys.time())

# --- (B) Cox model: reuse the published LASSO term-selection approach ------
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

baseline_df <- mutate(surv_raw_df, sold = TRUE) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na() %>%
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales, ~5.8% of rows) from the fit.
  filter(duration > 0)

message("selecting cox terms ", Sys.time())
cox_terms <- select_cox_terms(baseline_df)
message("cox terms selected, n=", length(cox_terms), " ", Sys.time())

numeric_terms <- baseline_df %>% select(all_of(cox_terms)) %>% select(where(is.numeric)) %>% names()
scale_stats <- tibble(
  term = numeric_terms,
  mean = map_dbl(numeric_terms, ~ mean(baseline_df[[.x]])),
  sd = map_dbl(numeric_terms, ~ sd(baseline_df[[.x]]))
)

design_df <- baseline_df %>%
  select(all_of(cox_terms), duration, sold) %>%
  mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))

message("fitting cox model ", Sys.time())
cox_fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
message("cox model fit ", Sys.time())

standardize_for_cox <- function(.data) {
  for (i in seq_len(nrow(scale_stats))) {
    v <- scale_stats$term[i]
    if (v %in% names(.data)) .data[[v]] <- (.data[[v]] - scale_stats$mean[i]) / scale_stats$sd[i]
  }
  .data
}

#' Simulate predicted survival (time-to-sale) under alternative offer prices
#' for a given vehicle, holding its other characteristics fixed.
#'
#' @param vehicle_features a 1-row tibble with the same columns as `df`
#'   (id, date, price, and ML predictors), used to predict the fair-price
#'   benchmark; any of `cox_terms` not already present in `vehicle_features`
#'   (e.g. raw accessory dummies only present in the Cox-side data) should
#'   also be attached as columns before calling.
#' @param candidate_offer_prices numeric vector of offer prices to evaluate.
#' @return tibble with offer_price, fair_price, price_diff, and the Cox
#'   model's predicted median days-to-sale at each candidate price.
simulate_survival_by_offer_price <- function(vehicle_features, candidate_offer_prices) {
  baked_vehicle <- bake(rec_prep, vehicle_features)
  fair_price <- as.numeric(exp(predict(price_model, new_data = baked_vehicle)$.pred * LOG_PRICE_SD + LOG_PRICE_MEAN))

  base_cov <- vehicle_features %>% select(any_of(setdiff(cox_terms, c("price_diff", "offer_price"))))
  newdata <- tibble(offer_price = candidate_offer_prices) %>%
    mutate(price_diff = offer_price / fair_price) %>%
    bind_cols(base_cov[rep(1, length(candidate_offer_prices)), , drop = FALSE]) %>%
    standardize_for_cox()

  sf <- survfit(cox_fit, newdata = newdata)
  med <- summary(sf)$table[, "median"]

  tibble(
    offer_price = candidate_offer_prices,
    fair_price = fair_price,
    price_diff = candidate_offer_prices / fair_price,
    median_days_to_sale = as.numeric(med)
  )
}

# --- Demo on one real, fully-observed vehicle -------------------------------
common_ids <- intersect(df$id, baseline_df$id)
demo_id <- common_ids[1]

vehicle_features <- df %>% filter(id == demo_id)
extra_cox_cols <- baseline_df %>%
  filter(id == demo_id) %>%
  select(any_of(setdiff(cox_terms, c(names(vehicle_features), "price_diff", "offer_price"))))
vehicle_features <- bind_cols(vehicle_features, extra_cox_cols)

demo_fair_price <- as.numeric(exp(
  predict(price_model, new_data = bake(rec_prep, vehicle_features))$.pred * LOG_PRICE_SD + LOG_PRICE_MEAN
))
candidate_prices <- round(demo_fair_price * seq(0.7, 1.3, by = 0.075))
message("running demo simulation ", Sys.time())
demo_result <- simulate_survival_by_offer_price(vehicle_features, candidate_prices)
print(demo_result)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(demo_result, "robustness_data/10_simulate_survival_demo.csv")

write_lines(
  c(
    "Seller-pricing interpretation helper -- note",
    "==============================================",
    str_glue("simulate_survival_by_offer_price() demoed on vehicle id={demo_id}."),
    str_glue("Price-benchmark model: a single boost_tree fit (published tuned hyperparameters,"),
    "no re-tuning), same architecture as the main pipeline's rolling-subsample model.",
    str_glue("Cox model: {length(cox_terms)} LASSO-selected terms (same 1-SE selection rule as the"),
    "published pipeline), refit unregularized; numeric covariates standardized using the training",
    "sample's mean/sd, with the same scaling re-applied to new candidate offer prices at call time.",
    "median_days_to_sale is read from summary(survfit(cox_fit, newdata=...))$table -- NA entries",
    "occur if the median survival time exceeds the observed follow-up window for that price_diff.",
    "This function is for interpretation/demonstration only and does not replace or retrain the",
    "main model; see robustness_data/10_simulate_survival_demo.csv for the full output."
  ),
  "robustness_data/10_simulate_survival_note.txt"
)
