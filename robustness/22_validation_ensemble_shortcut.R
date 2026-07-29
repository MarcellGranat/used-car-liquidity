library(tidyverse)
library(tidymodels)
library(kknn)

START_TIME <- Sys.time()
OUTPUT_RDS <- "robustness_data/22_validation_ensemble_predictions.rds"
OUTPUT_CSV <- "robustness_data/22_validation_ensemble_metrics.csv"
MODEL_COLS <- c("boost_tree", "lm", "mlp", "nearest_neighbor", "rand_forest", "svm", "tree")
TUNE_FILES <- str_c("data/", MODEL_COLS, "_tune.RData")

print_stage <- function(stage, eta) {
  elapsed <- round(as.numeric(difftime(Sys.time(), START_TIME, units = "mins")), 1)
  message(str_glue("[{format(Sys.time(), '%H:%M:%S')}] {stage} | elapsed: {elapsed} min | ETA: {eta}"))
}

load_tuned_models <- function() {
  walk(TUNE_FILES, ~ load(.x, envir = .GlobalEnv))

  tibble(model = MODEL_COLS) %>%
    mutate(
      spec = map(model, ~ get(str_c(.x, "_spec"))),
      tuning = map(model, ~ get(str_c(.x, "_tune"))),
      model_rec = map(model, ~ if (.x == "boost_tree") boost_rec else rec),
      wf = map(model_rec, ~ add_recipe(workflow(), .x)),
      fwf = map2(wf, spec, ~ add_model(.x, .y)),
      fwf = map2(fwf, tuning, ~ finalize_workflow(.x, select_best(.y, metric = "rsq")))
    )
}

fit_predict_fold <- function(model_name, workflow_fit, split, fold_id) {
  print_stage(
    str_glue("Fitting {model_name} on validation fold {fold_id}"),
    "depends on model; selected-hyperparameter shortcut is still expected within 1-3 hours"
  )

  training_set <- rsample::analysis(split)
  validation_set <- rsample::assessment(split)
  fitted_model <- parsnip::fit(workflow_fit, training_set)

  predict(fitted_model, validation_set) %>%
    transmute(
      fold_id = fold_id,
      row_id = row_number(),
      price = validation_set$price,
      model = model_name,
      pred = .pred
    )
}

calc_metrics <- function(prediction_df) {
  prediction_df %>%
    group_by(fold_id, model) %>%
    summarise(
      sst = sum((price - mean(price))^2),
      sse = sum((price - pred)^2),
      rsq = 1 - sse / sst,
      n = n(),
      .groups = "drop"
    ) %>%
    group_by(model) %>%
    summarise(
      n_folds = n(),
      n_obs = sum(n),
      rsq_mean = mean(rsq),
      rsq_sd = sd(rsq),
      rsq_se = rsq_sd / sqrt(n_folds),
      rsq_low = rsq_mean - rsq_se,
      rsq_high = rsq_mean + rsq_se,
      rsq_min = min(rsq),
      rsq_max = max(rsq),
      .groups = "drop"
    )
}

print_stage("Stage 1/5: loading setup, folds, and tuned model files", "about 1-3 min")
load("data/setup.RData") # folds, rec, boost_rec
model_df <- load_tuned_models()

print_stage("Stage 2/5: fitting selected models on existing validation folds", "about 1-3 hours")
validation_prediction_df <- pmap_dfr(
  expand_grid(model_row = seq_len(nrow(model_df)), fold_row = seq_len(nrow(folds))),
  function(model_row, fold_row) {
    fit_predict_fold(
      model_df$model[[model_row]],
      model_df$fwf[[model_row]],
      folds$splits[[fold_row]],
      folds$id[[fold_row]]
    )
  }
)

print_stage("Stage 3/5: computing validation ensemble predictions", "less than 5 min")
validation_prediction_df <- validation_prediction_df %>%
  pivot_wider(names_from = model, values_from = pred) %>%
  mutate(ensemble = rowMeans(across(all_of(MODEL_COLS)))) %>%
  pivot_longer(cols = c(all_of(MODEL_COLS), ensemble), names_to = "model", values_to = "pred")

print_stage("Stage 4/5: summarising validation R-squared values", "less than 2 min")
validation_metrics_df <- calc_metrics(validation_prediction_df)

dir.create("robustness_data", showWarnings = FALSE)
saveRDS(validation_prediction_df, OUTPUT_RDS)
write_csv(validation_metrics_df, OUTPUT_CSV)
print(validation_metrics_df %>% arrange(desc(rsq_mean)), n = Inf)

print_stage("Stage 5/5: saved validation ensemble outputs", "complete")
