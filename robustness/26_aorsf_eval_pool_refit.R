library(tidyverse)
library(survival)
library(glmnet)
library(aorsf)

# Refit RSF on the SAME shared 60,000-row eval_pool and k=5 fold assignment
# that robustness/15_cox_price_vs_ratio_rsf.R uses for Cox (identical seed/
# construction), but using aorsf at the hyperparameters found by the full-
# population tuning grid (robustness/24_aorsf_full_population_tuning.R),
# instead of ranger at the 100,000-row-subsample-tuned hyperparameters.
#
# This is the number that belongs in Table 5's "Concordance" cell: unlike
# robustness/22_rsf_full_population_fit.R's full-population single fit, this
# keeps the identical-resampling-protocol fix for Reviewer #2's point 2
# (Cox and RSF evaluated on the same sample/folds) -- only the hyperparameters
# and the fitting engine change, not the evaluation protocol.
#
# Usage: Rscript robustness/26_aorsf_eval_pool_refit.R [price_diff|offer_price]
# (defaults to price_diff). Writes robustness_data/26_*; does not touch any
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
message("baseline_df n=", nrow(baseline_df))
rm(censored_pop_df, surv_raw_df); invisible(gc())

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
message("  n_terms=", length(terms_v))

# Hyperparameters from the full-population aorsf tuning grid (script 24).
tuned_path <- sprintf("robustness_data/24_aorsf_full_population_best_%s.csv", PRICE_VAR)
stopifnot(file.exists(tuned_path))
tuned <- read_csv(tuned_path, show_col_types = FALSE)
mtry          <- tuned$mtry
min_node_size <- tuned$min_node_size
num_trees     <- tuned$num_trees
message("Using full-population-tuned hyperparameters: mtry=", mtry,
        " min.node.size=", min_node_size, " num.trees=", num_trees)

# EXACTLY script 15's eval_pool construction (same seed/order -> identical rows).
make_folds <- function(n, k = 5L, seed = 123L) {
  set.seed(seed)
  sample(rep(seq_len(k), length.out = n))
}
make_eval_pool <- function(.data, n_eval = 6e4, seed = 123L) {
  set.seed(seed)
  .data %>% filter(duration > 0) %>% sample_n(min(n_eval, sum(.data$duration > 0)))
}
eval_pool <- make_eval_pool(baseline_df, n_eval = 6e4, seed = 123)
message("eval_pool n=", nrow(eval_pool))

eval_design <- eval_pool %>%
  dplyr::select(all_of(terms_v), duration, sold) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  mutate(across(where(is.logical) & !any_of("sold"), as.factor))

n_eval <- nrow(eval_design)
k <- 5L
folds <- make_folds(n_eval, k, seed = 123)

message("Fitting aorsf k=", k, "-fold on eval_pool ", Sys.time())
fold_conc <- numeric(k)
oof_risk  <- numeric(n_eval)
for (fold in seq_len(k)) {
  message("  fold ", fold, "/", k, " ", Sys.time())
  tr <- eval_design[folds != fold, ]
  te <- eval_design[folds == fold, ]
  fit <- orsf(
    data            = tr,
    formula         = Surv(duration, sold) ~ .,
    n_tree          = num_trees,
    mtry            = mtry,
    leaf_min_obs    = min_node_size,
    n_thread        = N_THREADS,
    importance      = "none",
    attach_data     = FALSE,
    verbose_progress = FALSE
  )
  risk <- as.numeric(predict(fit, new_data = te, pred_type = "mort"))
  oof_risk[folds == fold] <- risk
  conc <- concordance(Surv(te$duration, te$sold) ~ risk)$concordance
  fold_conc[fold] <- max(conc, 1 - conc)
  message("    fold concordance=", round(fold_conc[fold], 4))
  rm(fit, tr, te, risk); invisible(gc(FALSE))
}
overall_conc <- concordance(Surv(eval_design$duration, eval_design$sold) ~ oof_risk)$concordance
overall_conc <- max(overall_conc, 1 - overall_conc)
conc_se <- sd(fold_conc) / sqrt(k)

message("Overall OOF concordance=", round(overall_conc, 4), " SE=", round(conc_se, 4))

result <- tibble(
  price_var      = PRICE_VAR,
  n              = n_eval,
  n_events       = sum(eval_design$sold, na.rm = TRUE),
  n_terms        = length(terms_v),
  mtry           = mtry,
  min_node_size  = min_node_size,
  num_trees      = num_trees,
  engine         = "aorsf",
  concordance_cv = round(overall_conc, 4),
  concordance_se = round(conc_se, 4)
)
print(result)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(result, sprintf("robustness_data/26_aorsf_eval_pool_refit_%s.csv", PRICE_VAR))
message("Done ", Sys.time())
