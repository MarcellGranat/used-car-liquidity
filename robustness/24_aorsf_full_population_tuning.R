library(tidyverse)
library(survival)
library(glmnet)
library(aorsf)

# Re-run the RSF hyperparameter grid search directly on the FULL population,
# using aorsf instead of ranger. robustness/15_cox_price_vs_ratio_rsf.R tuned
# via ranger on a 100,000-row subsample because fitting ranger repeatedly at
# full scale was intractable (and a single full-population ranger refit at
# the winning combo later OOM'd five times, ~50h wasted -- see
# robustness/22_rsf_full_population_fit.R). aorsf benchmarked flat ~4-6GB RSS
# from n=20,000 to n=200,000 at these candidate hyperparameters, with runtime
# extrapolating to well under an hour per fit at full population -- making a
# genuine full-population grid search (no subsampling anywhere) tractable.
#
# Per combo, this uses aorsf's own out-of-bag Harrell's C-statistic (computed
# during the single fit) as the selection criterion -- NOT a k-fold refit
# loop like script 15's ranger grid used. A k-fold loop here (k refits per
# combo) would multiply an already ~20-35 min full-population fit by k,
# which is avoidable: OOB evaluation already gives a held-out-sample
# estimate without needing a separate refit.
#
# Usage: Rscript robustness/24_aorsf_full_population_tuning.R [price_diff|offer_price]
# (defaults to price_diff). Writes robustness_data/24_*; does not touch any
# existing robustness output.

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")
N_THREADS <- min(4L, parallel::detectCores())
COX_TUNE_N <- 1e4
PRICE_VAR <- {
  arg <- commandArgs(trailingOnly = TRUE)
  if (length(arg) >= 1 && arg[1] %in% c("price_diff", "offer_price")) arg[1] else "price_diff"
}
message("PRICE_VAR = ", PRICE_VAR)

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
message("baseline_df (right-censored) n=", nrow(baseline_df))
rm(censored_pop_df, surv_raw_df); invisible(gc())

# Same LASSO term selection as script 15 (same seed/n_cv/exclude_vars ->
# identical terms_a/terms_b).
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

message("Re-selecting LASSO terms for ", PRICE_VAR, " ", Sys.time())
if (PRICE_VAR == "price_diff") {
  terms_v <- select_cox_terms(baseline_df)
} else {
  terms_v <- select_cox_terms(baseline_df, exclude_vars = "price_diff")
  if (!"offer_price" %in% terms_v) terms_v <- c(terms_v, "offer_price")
}
p <- length(terms_v)
message("  n_terms=", p)

# aorsf requires duration > 0 and does not accept logical-typed columns.
# sold stays logical -- aorsf/Surv() handles it correctly as the status
# variable (verified: factor-coded vs logical-coded status give equivalent
# OOB concordance), and converting it to factor would break downstream
# sum(design_df$sold) calls.
design_df <- baseline_df %>%
  filter(duration > 0) %>%
  dplyr::select(all_of(terms_v), duration, sold) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  mutate(across(where(is.logical) & !any_of("sold"), as.factor))
rm(baseline_df); invisible(gc())
message("design_df n=", nrow(design_df))

# Same 8-point grid as script 15's ranger tuning, for comparability.
grid <- expand_grid(
  mtry_frac     = c(sqrt(p) / p, 1 / 3),
  min.node.size = c(3, 20),
  num.trees     = c(100, 200)
) %>%
  mutate(mtry = pmax(1L, round(mtry_frac * p)))
print(grid)

# Progress CSV, appended after every combo -- so a crash mid-grid (as
# happened once: memory accumulated across iterations because the fit
# object wasn't released between combos, OOM'ing on combo 4 of 8 despite no
# single combo being expensive) doesn't lose already-completed combos.
progress_path <- sprintf("robustness_data/24_aorsf_full_population_tuning_%s_progress.csv", PRICE_VAR)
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
grid_path <- sprintf("robustness_data/24_aorsf_full_population_tuning_%s.csv", PRICE_VAR)
write_csv(grid %>% arrange(desc(oob_concordance)), grid_path)
message("Saved ", grid_path)

best_result <- tibble(
  price_var       = PRICE_VAR,
  n               = nrow(design_df),
  n_events        = sum(design_df$sold, na.rm = TRUE),
  n_terms         = p,
  mtry            = best$mtry,
  min_node_size   = best$min.node.size,
  num_trees       = best$num.trees,
  num_threads     = N_THREADS,
  engine          = "aorsf",
  concordance_oob = round(best$oob_concordance, 4),
  tune_runtime_sec = round(tune_runtime_sec, 2)
)
print(best_result)
write_csv(best_result, sprintf("robustness_data/24_aorsf_full_population_best_%s.csv", PRICE_VAR))

message("Done ", Sys.time())
