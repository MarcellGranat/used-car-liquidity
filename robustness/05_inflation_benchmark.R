library(tidyverse)
library(tidymodels)

message("loading data ", Sys.time())
load("data/setup.RData") # df, training_df, rec_prep, boost_rec, wf, boost_wf
load("data/boost_tree_tune.RData")
load("data/fair_prices_df.RData") # fitted_values_df-equivalent already baked in regeneration
message("data loaded ", Sys.time())

# --- Metric helper ----------------------------------------------------------
compute_metrics <- function(actual, pred) {
  tibble(
    rsq = 1 - sum((actual - pred)^2) / sum((actual - mean(actual))^2),
    rmse = sqrt(mean((actual - pred)^2)),
    mae = mean(abs(actual - pred))
  )
}

# --- (a) Existing rolling-subsample approach: per-chunk in-sample fit -------
sold_chunks <- fair_prices_df %>% ungroup() %>% filter(m < max(m)) # exclude the unsold-population chunk

rolling_metrics_df <- sold_chunks %>%
  transmute(
    m,
    metrics = map2(baked, fit, ~ compute_metrics(.x$price, .y$.pred))
  ) %>%
  unnest(metrics)

rolling_summary <- rolling_metrics_df %>%
  summarise(
    method = "existing rolling-subsample (per-9000-row-chunk refit)",
    n_chunks = n(), n_obs = sum(sapply(sold_chunks$baked, nrow)),
    rsq_mean = mean(rsq), rsq_se = sd(rsq) / sqrt(n()),
    rmse_mean = mean(rmse), rmse_se = sd(rmse) / sqrt(n()),
    mae_mean = mean(mae), mae_se = sd(mae) / sqrt(n())
  )

# --- (b) Benchmark: single global model with listing quarter as a predictor
df_time <- df %>% mutate(time_quarter = factor(as.character(lubridate::quarter(date, with_year = TRUE))))
training_time <- df_time %>% filter(date < "2021-07-01")

rec_prep_time <- recipe(price ~ ., data = training_time) %>%
  step_log(all_outcomes()) %>%
  step_rm(id, date) %>%
  step_normalize(all_numeric()) %>%
  step_corr(all_numeric()) %>%
  step_zv(all_numeric()) %>%
  prep(retain = TRUE)

boost_rec_time <- recipe(price ~ ., data = juice(rec_prep_time)) %>%
  step_dummy(all_nominal(), one_hot = TRUE)

wf_time <- workflow() %>%
  add_recipe(boost_rec_time) %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))

message("fitting time-aware model ", Sys.time())
model_time <- parsnip::fit(wf_time, juice(rec_prep_time))
message("time-aware model fit ", Sys.time())

# Evaluate the single global quarter-aware model on the *same* rolling chunks
# the existing approach uses (rebuilt by the identical date-ordered, 9000-row
# blocking rule), for a like-for-like comparison.
chunked_time_df <- df_time %>%
  arrange(date) %>%
  mutate(m = row_number() %/% 9000 + 1) %>%
  filter(m %in% sold_chunks$m) %>%
  group_by(m) %>%
  nest(id_col = c(id, date), data = -c(id, date, m)) %>%
  ungroup()

benchmark_metrics_df <- chunked_time_df %>%
  mutate(
    # recipes::bake() requires step_rm(id, date)'s input columns present even
    # though the step itself drops them (see codes/predict_price.R fix).
    baked = map2(id_col, data, ~ bake(rec_prep_time, bind_cols(.x, .y))),
    pred = map(baked, ~ predict(model_time, new_data = .)),
    metrics = map2(baked, pred, ~ compute_metrics(.x$price, .y$.pred))
  ) %>%
  select(m, metrics) %>%
  unnest(metrics)

benchmark_summary <- benchmark_metrics_df %>%
  summarise(
    method = "benchmark: single model with listing-quarter predictor",
    n_chunks = n(), n_obs = sum(sapply(chunked_time_df$data, nrow)),
    rsq_mean = mean(rsq), rsq_se = sd(rsq) / sqrt(n()),
    rmse_mean = mean(rmse), rmse_se = sd(rmse) / sqrt(n()),
    mae_mean = mean(mae), mae_se = sd(mae) / sqrt(n())
  )

comparison_df <- bind_rows(rolling_summary, benchmark_summary)
print(comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, "robustness_data/05_inflation_benchmark_comparison.csv")

write_lines(
  c(
    "Inflation robustness -- note",
    "=============================",
    "Both methods are evaluated identically: per-9000-row date-ordered chunk, in-sample",
    "(matching how the existing rolling-subsample method's price_to_value predictions are",
    "generated and used downstream -- this is the same basis as the published methodology,",
    "not an independent held-out test).",
    "The benchmark fits ONE boost_tree model (same tuned hyperparameters as the main pipeline)",
    "on the pre-July-2021 training window with an added listing-quarter factor, then scores",
    "every chunk with that single model -- versus the existing approach's separate refit per chunk."
  ),
  "robustness_data/05_inflation_benchmark_note.txt"
)
