library(tidyverse)
library(survival)
library(glmnet)
library(aorsf)

# Re-run the RSF hyperparameter grid search directly on the FULL 90-110%
# price-to-value range subset (range_df, ~461,667 rows), using aorsf. See
# robustness/24_aorsf_full_population_tuning.R for the full rationale --
# same approach, applied to range_df instead of the full population.
#
# Per combo, this uses aorsf's own out-of-bag Harrell's C-statistic from a
# single fit (not a k-fold refit loop). attach_data=FALSE throughout, since
# tuning only needs the OOB stat, not predictions -- robustness/23_rsf_range_full_fit.R
# does the separate final fit (at the winning combo found here, with
# write.forest/attach_data enabled) needed for Figure 7's predictions.
#
# Writes robustness_data/25_*; does not touch any existing robustness output.

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")
N_THREADS <- min(4L, parallel::detectCores())
COX_TUNE_N <- 1e4

message("Loading data ", Sys.time())
load("data/surv_raw_df.RData")
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")
message("Data loaded ", Sys.time())

baseline_df <- bind_rows(
  mutate(surv_raw_df, sold = TRUE) %>% mutate(across(where(is.factor), as.character)),
  censored_pop_df %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
message("baseline_df n=", nrow(baseline_df))

q05 <- as.numeric(quantile(baseline_df$price_diff, 0.05, na.rm = TRUE))
q95 <- as.numeric(quantile(baseline_df$price_diff, 0.95, na.rm = TRUE))
range_df <- baseline_df %>% filter(price_diff >= q05, price_diff <= q95)
message("range_df (5-95pct: ", round(q05, 4), "-", round(q95, 4), ") n=", nrow(range_df))
rm(censored_pop_df, surv_raw_df, baseline_df); invisible(gc())

select_cox_terms <- function(.data, exclude_vars = character(0), seed = 123, n_cv = COX_TUNE_N) {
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

message("Re-selecting R1 LASSO terms on range_df ", Sys.time())
terms_r1 <- select_cox_terms(range_df)
p <- length(terms_r1)
message("  n_terms=", p)

design_df <- range_df %>%
  filter(duration > 0) %>%
  dplyr::select(all_of(terms_r1), duration, sold) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  mutate(across(where(is.logical) & !any_of("sold"), as.factor))
rm(range_df); invisible(gc())
message("design_df n=", nrow(design_df))

grid <- expand_grid(
  mtry_frac     = c(sqrt(p) / p, 1 / 3),
  min.node.size = c(3, 20),
  num.trees     = c(100, 200)
) %>%
  mutate(mtry = pmax(1L, round(mtry_frac * p)))
print(grid)

progress_path <- "robustness_data/25_aorsf_range_full_population_tuning_progress.csv"
if (file.exists(progress_path)) file.remove(progress_path)

tune_t0 <- Sys.time()
grid_results <- map_dfr(seq_len(nrow(grid)), function(i) {
  message("grid ", i, "/", nrow(grid), ": mtry=", grid$mtry[i],
          " min.node.size=", grid$min.node.size[i], " num.trees=", grid$num.trees[i], " ", Sys.time())
  combo_t0 <- Sys.time()
  fit <- orsf(
    data            = design_df,
    formula         = Surv(duration, sold) ~ .,
    n_tree          = grid$num.trees[i],
    mtry            = grid$mtry[i],
    leaf_min_obs    = grid$min.node.size[i],
    n_thread        = N_THREADS,
    importance      = "none",
    oobag_pred_type = "risk",
    attach_data     = FALSE,
    verbose_progress = FALSE
  )
  combo_runtime_sec <- as.numeric(difftime(Sys.time(), combo_t0, units = "secs"))
  oob_concordance <- fit$eval_oobag$stat_values[length(fit$eval_oobag$stat_values)]
  message("  combo ", i, " oob_concordance=", round(oob_concordance, 4),
          " runtime=", round(combo_runtime_sec, 1), "s")
  row <- tibble(
    combo = i, mtry = grid$mtry[i], min.node.size = grid$min.node.size[i],
    num.trees = grid$num.trees[i], oob_concordance = oob_concordance,
    runtime_sec = combo_runtime_sec
  )
  write_csv(row, progress_path, append = file.exists(progress_path))
  rm(fit); invisible(gc(FALSE))
  tibble(oob_concordance = oob_concordance, runtime_sec = combo_runtime_sec)
})
tune_runtime_sec <- as.numeric(difftime(Sys.time(), tune_t0, units = "secs"))

grid <- bind_cols(grid, grid_results)
best <- grid %>% arrange(desc(oob_concordance), num.trees, mtry) %>% slice(1)
message("Best: mtry=", best$mtry, " (frac=", round(best$mtry_frac, 3),
        "), min.node.size=", best$min.node.size, ", num.trees=", best$num.trees,
        ", oob_concordance=", round(best$oob_concordance, 4),
        "; total tuning runtime=", round(tune_runtime_sec, 1), "s (",
        round(tune_runtime_sec / 60, 1), " min)")

dir.create("robustness_data", showWarnings = FALSE)
write_csv(grid %>% arrange(desc(oob_concordance)), "robustness_data/25_aorsf_range_full_population_tuning.csv")

best_result <- tibble(
  price_var        = "price_diff",
  n                = nrow(design_df),
  n_events         = sum(design_df$sold, na.rm = TRUE),
  n_terms          = p,
  mtry             = best$mtry,
  min_node_size    = best$min.node.size,
  num_trees        = best$num.trees,
  num_threads      = N_THREADS,
  engine           = "aorsf",
  concordance_oob  = round(best$oob_concordance, 4),
  tune_runtime_sec = round(tune_runtime_sec, 2)
)
print(best_result)
write_csv(best_result, "robustness_data/25_aorsf_range_full_population_best.csv")

message("Done ", Sys.time())
