library(tidyverse)

load("data/base_predict_folds2.RData") # base_predict_folds2_df

model_cols <- c("boost_tree", "lm", "mlp", "nearest_neighbor", "rand_forest", "svm", "tree")

fold_metrics_df <- base_predict_folds2_df %>%
  select(id, testing) %>%
  unnest(testing) %>%
  mutate(ensemble = rowMeans(across(all_of(model_cols)))) %>%
  pivot_longer(cols = c(all_of(model_cols), ensemble), names_to = "model", values_to = "pred") %>%
  group_by(id, model) %>%
  summarise(
    SST = sum((price - mean(price))^2),
    SSE = sum((price - pred)^2),
    rsq = 1 - SSE / SST,
    rmse = sqrt(mean((price - pred)^2)),
    mae = mean(abs(price - pred)),
    n = n(),
    .groups = "drop"
  )

benchmark_df <- fold_metrics_df %>%
  group_by(model) %>%
  summarise(
    n_folds = n(),
    n_obs = sum(n),
    rsq_mean = mean(rsq), rsq_se = sd(rsq) / sqrt(n()),
    rmse_mean = mean(rmse), rmse_se = sd(rmse) / sqrt(n()),
    mae_mean = mean(mae), mae_se = sd(mae) / sqrt(n()),
    .groups = "drop"
  ) %>%
  mutate(is_ensemble = model == "ensemble") %>%
  arrange(desc(rsq_mean))

cat("Note: price and predictions are on the standardised log(price) scale used\n")
cat("internally by the existing pipeline (no setup.RData/training_df available\n")
cat("in this repo to recover the original HUF back-transform constants), so\n")
cat("RMSE/MAE below are standardised-scale, directly comparable across models.\n\n")
print(benchmark_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(benchmark_df, "robustness_data/08_ensemble_benchmark.csv")

cat("\nEnsemble rank by R2:", which(benchmark_df$model == "ensemble"), "of", nrow(benchmark_df), "\n")
cat("Best single model:", benchmark_df$model[1], "R2 =", round(benchmark_df$rsq_mean[1], 4), "\n")
ens_row <- filter(benchmark_df, model == "ensemble")
cat("Ensemble: R2 =", round(ens_row$rsq_mean, 4), " RMSE =", round(ens_row$rmse_mean, 4), " MAE =", round(ens_row$mae_mean, 4), "\n")
