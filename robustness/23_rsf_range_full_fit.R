library(tidyverse)
library(survival)
library(glmnet)
library(aorsf)

# Confirmatory single RSF fit on the FULL 90-110% price-to-value range
# subset (range_df, ~461,667 rows), at the hyperparameters tuned/reused in
# robustness/19_price_range_90_110.R (rescaled from script 15's 100,000-row
# ranger tuning grid). Subsample for tuning, then ONE refit at the optimal
# params on the complete (range-restricted) sample.
#
# Uses aorsf (oblique random survival forest) instead of ranger -- see
# robustness/22_rsf_full_population_fit.R for why: ranger OOM'd repeatedly
# (~50h wasted) at this scale with these hyperparameters, while aorsf
# benchmarked flat ~4-6GB RSS from n=20,000 to n=200,000 at the identical
# tuned mtry/min.node.size/num.trees. Same caveat as that script: aorsf is
# an oblique forest, not the axis-aligned ranger/logrank model used
# elsewhere in this analysis -- a practical substitute, not a re-tune.
#
# Serves TWO downstream consumers that both currently use a 60,000-row
# subsample of range_df instead of the full sample:
#   - robustness/19_price_range_90_110.R's R2 scenario (needs concordance_oob)
#   - robustness/20_redraw_figures.R's Figure 7 (needs predictions across a
#     price grid -- aorsf's predict(new_data=...) works fine with
#     attach_data=FALSE, so the saved fit here can be reused directly)
# Fitting once and saving the forest avoids two separate full-range refits.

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

# Same LASSO term selection as scripts 19/20 (same seed/n_cv -> identical terms_r1).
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
message("  n_terms=", length(terms_r1))

# Read the hyperparameters found by the full-range aorsf tuning grid
# (robustness/25_aorsf_range_full_population_tuning.R), not script 19's
# ranger-subsample-tuned values -- this fit uses the combo that actually won
# when tuned directly on the complete range_df.
comparison_path <- "robustness_data/25_aorsf_range_full_population_best.csv"
stopifnot(file.exists(comparison_path))
tuned_row <- read_csv(comparison_path, show_col_types = FALSE)
mtry          <- tuned_row$mtry
min_node_size <- tuned_row$min_node_size
num_trees     <- tuned_row$num_trees
message("Using full-population-tuned hyperparameters from script 25: mtry=", mtry,
        " min.node.size=", min_node_size, " num.trees=", num_trees)

# aorsf requires duration > 0 and does not accept logical-typed columns.
# sold stays logical -- aorsf/Surv() handles it correctly as the status
# variable, and converting it to factor breaks sum(design_df$sold) below.
design_df <- range_df %>%
  filter(duration > 0) %>%
  dplyr::select(all_of(terms_r1), duration, sold) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  mutate(across(where(is.logical) & !any_of("sold"), as.factor))
rm(range_df); invisible(gc())

message("Fitting aorsf on FULL range_df (n=", nrow(design_df), ") num.threads=", N_THREADS, " ", Sys.time())
t0 <- Sys.time()
full_fit <- orsf(
  data            = design_df,
  formula         = Surv(duration, sold) ~ .,
  n_tree          = num_trees,
  mtry            = mtry,
  leaf_min_obs    = min_node_size,
  n_thread        = N_THREADS,
  importance      = "none",
  oobag_pred_type = "risk",
  attach_data     = FALSE,
  verbose_progress = FALSE
)
runtime_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
message("Fit done ", Sys.time(), " runtime=", round(runtime_sec, 1), "s")
concordance_oob <- full_fit$eval_oobag$stat_values[length(full_fit$eval_oobag$stat_values)]
message("  concordance_oob=", round(concordance_oob, 4))

dir.create("robustness_data", showWarnings = FALSE)
saveRDS(full_fit, "robustness_data/23_rsf_range_full_forest.rds")
saveRDS(terms_r1, "robustness_data/23_rsf_range_full_forest_terms.rds")
message("Saved forest + terms")

result <- tibble(
  price_var       = "price_diff",
  n               = nrow(design_df),
  n_events        = sum(design_df$sold, na.rm = TRUE),
  n_terms         = length(terms_r1),
  mtry            = mtry,
  min_node_size   = min_node_size,
  num_trees       = num_trees,
  num_threads     = N_THREADS,
  engine          = "aorsf",
  concordance_oob = round(concordance_oob, 4),
  runtime_sec     = round(runtime_sec, 2)
)
print(result)
write_csv(result, "robustness_data/23_rsf_range_full_fit.csv")

message("Done ", Sys.time())
