library(tidyverse)
library(tidymodels)

# Extension of robustness/05_inflation_benchmark.R: the existing benchmark
# uses listing QUARTER as the time-trend proxy in a single global XGBoost
# model. This script adds a MONTH version to check whether finer temporal
# granularity improves the quarter-aware benchmark -- and whether it closes
# the remaining gap vs the rolling-subsample approach.
#
# Both the quarter and month global models are evaluated on the identical
# rolling-chunk scheme used in 05_inflation_benchmark.R, so the comparison
# is like-for-like.

message("Loading data ", Sys.time())
load("data/setup.RData")          # df, training_df, rec_prep, boost_rec, wf, boost_wf
load("data/boost_tree_tune.RData")  # boost_tree_tune, boost_tree_spec
load("data/fair_prices_df.RData")   # fair_prices_df (existing rolling-subsample fits)
message("Data loaded ", Sys.time())

compute_metrics <- function(actual, pred) {
  tibble(
    rsq  = 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2),
    rmse = sqrt(mean((actual - pred)^2)),
    mae  = mean(abs(actual - pred))
  )
}

# -- (A) Existing rolling-subsample in-sample metrics (from 05) ---------------
sold_chunks <- fair_prices_df %>% ungroup() %>% filter(m < max(m))

rolling_summary <- sold_chunks %>%
  transmute(m, metrics = map2(baked, fit, ~ compute_metrics(.x$price, .y$.pred))) %>%
  unnest(metrics) %>%
  summarise(
    method   = "rolling-subsample (per-9000-row chunk, re-fit per chunk)",
    n_chunks = n(), n_obs = sum(sapply(sold_chunks$baked, nrow)),
    rsq_mean = mean(rsq), rsq_se = sd(rsq) / sqrt(n()),
    rmse_mean = mean(rmse), rmse_se = sd(rmse) / sqrt(n()),
    mae_mean  = mean(mae),  mae_se  = sd(mae)  / sqrt(n())
  )

# -- (B) Single global model with QUARTER predictor (from 05) -----------------
df_quarter <- df %>%
  mutate(time_quarter = factor(as.character(lubridate::quarter(date, with_year = TRUE))))
training_quarter <- df_quarter %>% filter(date < "2021-07-01")

rec_prep_quarter <- recipe(price ~ ., data = training_quarter) %>%
  step_log(all_outcomes()) %>%
  step_rm(id, date) %>%
  step_normalize(all_numeric()) %>%
  step_corr(all_numeric()) %>%
  step_zv(all_numeric()) %>%
  prep(retain = TRUE)

boost_rec_quarter <- recipe(price ~ ., data = juice(rec_prep_quarter)) %>%
  step_dummy(all_nominal(), one_hot = TRUE)

wf_quarter <- workflow() %>%
  add_recipe(boost_rec_quarter) %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))

message("Fitting quarter model ", Sys.time())
model_quarter <- parsnip::fit(wf_quarter, juice(rec_prep_quarter))
message("Quarter model fit ", Sys.time())

# -- (C) Single global model with MONTH predictor (new) -----------------------
df_month <- df %>%
  mutate(time_month = factor(format(date, "%Y-%m")))
training_month <- df_month %>% filter(date < "2021-07-01")

rec_prep_month <- recipe(price ~ ., data = training_month) %>%
  step_log(all_outcomes()) %>%
  step_rm(id, date) %>%
  step_normalize(all_numeric()) %>%
  step_corr(all_numeric()) %>%
  step_zv(all_numeric()) %>%
  prep(retain = TRUE)

boost_rec_month <- recipe(price ~ ., data = juice(rec_prep_month)) %>%
  step_dummy(all_nominal(), one_hot = TRUE)

wf_month <- workflow() %>%
  add_recipe(boost_rec_month) %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))

message("Fitting month model ", Sys.time())
model_month <- parsnip::fit(wf_month, juice(rec_prep_month))
message("Month model fit ", Sys.time())

# -- Evaluate both time-aware models on the same rolling chunks ----------------
chunk_ids <- sold_chunks$m

score_model_on_chunks <- function(df_with_time, rec_prep_t, model_t) {
  df_with_time %>%
    arrange(date) %>%
    mutate(m = row_number() %/% 9000 + 1) %>%
    filter(m %in% chunk_ids) %>%
    group_by(m) %>%
    nest(id_col = c(id, date), data = -c(id, date, m)) %>%
    ungroup() %>%
    mutate(
      baked   = map2(id_col, data, ~ bake(rec_prep_t, bind_cols(.x, .y))),
      pred    = map(baked, ~ predict(model_t, new_data = .)),
      metrics = map2(baked, pred, ~ compute_metrics(.x$price, .y$.pred))
    ) %>%
    select(m, metrics) %>%
    unnest(metrics)
}

message("Scoring quarter model on chunks ", Sys.time())
quarter_chunk_metrics <- score_model_on_chunks(df_quarter, rec_prep_quarter, model_quarter)

message("Scoring month model on chunks ", Sys.time())
month_chunk_metrics <- score_model_on_chunks(df_month, rec_prep_month, model_month)

summarise_chunks <- function(chunk_metrics, label) {
  chunk_metrics %>%
    summarise(
      method    = label,
      n_chunks  = n(),
      n_obs     = sum(sapply(sold_chunks$baked, nrow)),
      rsq_mean  = mean(rsq), rsq_se  = sd(rsq)  / sqrt(n()),
      rmse_mean = mean(rmse), rmse_se = sd(rmse) / sqrt(n()),
      mae_mean  = mean(mae),  mae_se  = sd(mae)  / sqrt(n())
    )
}

quarter_summary <- summarise_chunks(quarter_chunk_metrics, "single global model with listing-quarter predictor")
month_summary   <- summarise_chunks(month_chunk_metrics,   "single global model with listing-month predictor")

comparison_df <- bind_rows(rolling_summary, quarter_summary, month_summary)
print(comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, "robustness_data/13_month_vs_quarter_comparison.csv")

write_lines(
  c(
    "Month vs quarter time predictor -- note",
    "=========================================",
    "Extension of 05_inflation_benchmark.R: adds a month-level time dummy.",
    "All three methods are evaluated on the same rolling 9000-row date-ordered",
    "chunks (in-sample), matching 05's evaluation scheme for comparability.",
    "",
    "Rolling-subsample: separate XGBoost refit per chunk, no time dummy -- baseline.",
    "Quarter model: one global XGBoost fit trained on pre-2021-07-01 data with",
    "  time_quarter = lubridate::quarter(date, with_year = TRUE) as a factor.",
    "Month model: same but time_month = format(date, '%Y-%m') as a factor --",
    "  finer granularity (12 levels/year vs 4).",
    "",
    "If month R2 > quarter R2 >> rolling R2, fine-grained time adjustment matters.",
    "If rolling R2 >= month R2, the per-chunk refit absorbs inflation better than",
    "any global time dummy regardless of granularity."
  ),
  "robustness_data/13_month_vs_quarter_note.txt"
)

message("Done ", Sys.time())
