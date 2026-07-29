library(tidyverse)

START_TIME <- Sys.time()
INPUT_FILE <- "data/base_predict_folds2.RData"
OUTPUT_CSV <- "robustness_data/21_ensemble_model_comparison.csv"
OUTPUT_PDF <- "robustness_data/21_ensemble_model_comparison.pdf"
OUTPUT_PNG <- "robustness_data/21_ensemble_model_comparison.png"
VALIDATION_SHORTCUT_CSV <- "robustness_data/22_validation_ensemble_metrics.csv"
MODEL_COLS <- c("boost_tree", "lm", "mlp", "nearest_neighbor", "rand_forest", "svm", "tree")
TUNE_FILES <- str_c("data/", MODEL_COLS, "_tune.RData")

nice_model_name <- function(x) {
  case_when(
    x == "boost_tree" ~ "EXtreme Gradient Boosting Training",
    x == "ensemble" ~ "Seven-model ensemble",
    x == "lm" ~ "Ordinary Least Squares",
    x == "mlp" ~ "Single-hidden-layer neural network",
    x == "nearest_neighbor" ~ "K-Nearest Neighbor",
    x == "rand_forest" ~ "Random Forest",
    x == "svm" ~ "RBF support vector machines",
    x == "tree" ~ "Regression tree",
    TRUE ~ x
  )
}

print_stage <- function(stage, eta) {
  elapsed <- round(as.numeric(difftime(Sys.time(), START_TIME, units = "mins")), 1)
  message(str_glue("[{format(Sys.time(), '%H:%M:%S')}] {stage} | elapsed: {elapsed} min | ETA: {eta}"))
}

calc_testing_fold_metrics <- function(prediction_df) {
  prediction_df %>%
    select(id, testing) %>%
    unnest(testing) %>%
    mutate(ensemble = rowMeans(across(all_of(MODEL_COLS)))) %>%
    pivot_longer(
      cols = c(all_of(MODEL_COLS), ensemble),
      names_to = "model",
      values_to = "pred"
    ) %>%
    group_by(id, model) %>%
    summarise(
      sst = sum((price - mean(price))^2),
      sse = sum((price - pred)^2),
      rsq = 1 - sse / sst,
      n = n(),
      .groups = "drop"
    ) %>%
    mutate(set = "Testing")
}

calc_validation_tune_metrics <- function(tune_file) {
  tune_env <- new.env()
  load(tune_file, envir = tune_env)
  model <- str_remove(basename(tune_file), "_tune[.]RData$")
  tune_name <- str_c(model, "_tune")

  tune::show_best(get(tune_name, tune_env), metric = "rsq", n = 1) %>%
    select(rsq_mean = mean, rsq_se = std_err) %>%
    mutate(
      set = "Validation",
      model = model,
      n_folds = 10L,
      n_obs = NA_integer_,
      rsq_sd = NA_real_,
      rsq_low = rsq_mean - rsq_se,
      rsq_high = rsq_mean + rsq_se,
      rsq_min = NA_real_,
      rsq_max = NA_real_
    )
}

print_stage("Stage 1/5: loading saved fold predictions", "about 1-3 min")
load(INPUT_FILE) # base_predict_folds2_df

print_stage("Stage 2/5: reading validation R-squared values", "about 1-2 min")
validation_metrics_df <- if (file.exists(VALIDATION_SHORTCUT_CSV)) {
  read_csv(VALIDATION_SHORTCUT_CSV, show_col_types = FALSE) %>%
    mutate(set = "Validation")
} else {
  map_dfr(TUNE_FILES, calc_validation_tune_metrics)
}

print_stage("Stage 3/5: computing testing fold R-squared values, including ensemble", "about 1-2 min")
testing_metrics_df <- calc_testing_fold_metrics(base_predict_folds2_df)

print_stage("Stage 4/5: summarising fold means and ranges", "less than 1 min")
testing_summary_df <- testing_metrics_df %>%
  group_by(set, model) %>%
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

comparison_df <- bind_rows(validation_metrics_df, testing_summary_df) %>%
  mutate(
    model_label = nice_model_name(model),
    is_ensemble = model == "ensemble"
  )

model_order <- comparison_df %>%
  filter(set == "Testing") %>%
  arrange(rsq_mean) %>%
  pull(model_label)

plot_df <- comparison_df %>%
  mutate(
    model_label = factor(model_label, levels = model_order),
    set = factor(set, levels = c("Validation", "Testing"))
  )

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, OUTPUT_CSV)
print(comparison_df %>% arrange(desc(rsq_mean)), n = Inf)

print_stage("Stage 5/5: drawing and saving comparison chart", "less than 1 min")
comparison_plot <- ggplot(plot_df, aes(y = model_label, color = set, group = set)) +
  geom_errorbar(aes(xmin = rsq_low, xmax = rsq_high), position = position_dodge(width = 0.5), width = 0.18) +
  geom_point(aes(x = rsq_mean, shape = is_ensemble), position = position_dodge(width = 0.5), size = 2.1) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0.8, 1.0)) +
  scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 17), guide = "none") +
  labs(x = "R-squared", y = "Model", color = "CV sets") +
  theme_bw(base_size = 11) +
  theme(legend.position = "bottom")

ggsave(OUTPUT_PDF, comparison_plot, width = 7.2, height = 4.8)
ggsave(OUTPUT_PNG, comparison_plot, width = 7.2, height = 4.8, dpi = 300)

print_stage("Done: saved CSV, PDF, and PNG outputs", "complete")
