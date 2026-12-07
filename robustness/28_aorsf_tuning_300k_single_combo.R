library(tidyverse)
library(survival)
library(glmnet)
library(aorsf)

# Same full grid search as robustness/24b_aorsf_tuning_single_combo.R, but
# fit on a fixed 300,000-row random subsample of the analysis population
# instead of the complete population (n=483,339). Three of the eight
# offer_price configurations (all num.trees=200, combined with either a
# small min.node.size or a large mtry) could not be fit at the full
# population size even at n_thread=1 (see robustness_data/24_retry_*.log) --
# the OOM is tied to the final stored forest size (200 deep/wide trees), not
# a parallelism artifact. This subsample keeps the grid definition identical
# but reduces n enough to fit all 8 combinations, closing the gap left by
# the full-population grid. Re-run for ALL 8 combos (not just the 3 that
# failed) so the entire grid is on a single, consistent n for comparability.
#
# One (price_var, combo) pair per process invocation -- same process
# isolation pattern as 24b. Run via the bash loop in robustness/28_run_all.sh.
#
# Usage: Rscript robustness/28_aorsf_tuning_300k_single_combo.R <price_diff|offer_price> <combo_id> <mtry> <min_node_size> <num_trees>
# Appends one row to robustness_data/28_aorsf_tuning_300k_<price_var>_progress.csv

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")
N_THREADS <- min(4L, parallel::detectCores())
COX_TUNE_N <- 1e4
SUBSAMPLE_N <- 3e5

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 5)
PRICE_VAR     <- args[1]
COMBO_ID      <- as.integer(args[2])
MTRY          <- as.integer(args[3])
MIN_NODE_SIZE <- as.integer(args[4])
NUM_TREES     <- as.integer(args[5])
stopifnot(PRICE_VAR %in% c("price_diff", "offer_price"))
message("PRICE_VAR=", PRICE_VAR, " combo=", COMBO_ID, " mtry=", MTRY,
        " min_node_size=", MIN_NODE_SIZE, " num_trees=", NUM_TREES)

progress_path <- sprintf("robustness_data/28_aorsf_tuning_300k_%s_progress.csv", PRICE_VAR)
if (file.exists(progress_path)) {
  done <- read_csv(progress_path, show_col_types = FALSE)
  if (COMBO_ID %in% done$combo) {
    message("combo ", COMBO_ID, " already done -- skipping")
    quit(save = "no", status = 0)
  }
}

message("Loading data ", Sys.time())
load("data/surv_raw_df.RData")
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")
baseline_df <- bind_rows(
  mutate(surv_raw_df, sold = TRUE) %>% mutate(across(where(is.factor), as.character)),
  censored_pop_df %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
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

if (PRICE_VAR == "price_diff") {
  terms_v <- select_cox_terms(baseline_df)
} else {
  terms_v <- select_cox_terms(baseline_df, exclude_vars = "price_diff")
  if (!"offer_price" %in% terms_v) terms_v <- c(terms_v, "offer_price")
}
message("n_terms=", length(terms_v))

set.seed(123)
design_df <- baseline_df %>%
  filter(duration > 0) %>%
  dplyr::select(all_of(terms_v), duration, sold) %>%
  sample_n(min(SUBSAMPLE_N, nrow(.))) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  mutate(across(where(is.logical) & !any_of("sold"), as.factor))
rm(baseline_df); invisible(gc())
message("design_df n=", nrow(design_df), " (300k subsample)")

message("Fitting combo ", COMBO_ID, " ", Sys.time())
t0 <- Sys.time()
fit <- orsf(
  data            = design_df,
  formula         = Surv(duration, sold) ~ .,
  n_tree          = NUM_TREES,
  mtry            = MTRY,
  leaf_min_obs    = MIN_NODE_SIZE,
  n_thread        = N_THREADS,
  importance      = "none",
  oobag_pred_type = "risk",
  attach_data     = FALSE,
  verbose_progress = FALSE
)
runtime_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
oob_concordance <- fit$eval_oobag$stat_values[length(fit$eval_oobag$stat_values)]
message("combo ", COMBO_ID, " oob_concordance=", round(oob_concordance, 4),
        " runtime=", round(runtime_sec, 1), "s")

write_csv(
  tibble(combo = COMBO_ID, mtry = MTRY, min.node.size = MIN_NODE_SIZE,
         num.trees = NUM_TREES, n = nrow(design_df),
         oob_concordance = oob_concordance, runtime_sec = runtime_sec),
  progress_path, append = file.exists(progress_path)
)
message("Done ", Sys.time())
