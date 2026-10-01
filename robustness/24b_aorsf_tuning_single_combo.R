library(tidyverse)
library(survival)
library(glmnet)
library(aorsf)

# Fit ONE hyperparameter combo of the full-population aorsf tuning grid (see
# robustness/24_aorsf_full_population_tuning.R) as its own process. The
# all-combos-in-one-loop version kept OOM'ing partway through (even with
# rm()/gc() between iterations) on both price_diff (died on combo 8/8) and
# offer_price (died on combo 2/8) -- some memory isn't being released by R-
# level gc() alone across repeated orsf() calls in one session. Running each
# combo as a fresh process guarantees the OS reclaims everything between
# combos, at the cost of ~3s of repeated data loading per combo.
#
# Usage: Rscript robustness/24b_aorsf_tuning_single_combo.R <price_diff|offer_price> <combo_id> <mtry> <min_node_size> <num_trees>
# Appends one row to robustness_data/24_aorsf_full_population_tuning_<price_var>_progress.csv

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")
N_THREADS <- min(4L, parallel::detectCores())
COX_TUNE_N <- 1e4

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

design_df <- baseline_df %>%
  filter(duration > 0) %>%
  dplyr::select(all_of(terms_v), duration, sold) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  mutate(across(where(is.logical) & !any_of("sold"), as.factor))
rm(baseline_df); invisible(gc())
message("design_df n=", nrow(design_df))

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

progress_path <- sprintf("robustness_data/24_aorsf_full_population_tuning_%s_progress.csv", PRICE_VAR)
write_csv(
  tibble(combo = COMBO_ID, mtry = MTRY, min.node.size = MIN_NODE_SIZE,
         num.trees = NUM_TREES, oob_concordance = oob_concordance, runtime_sec = runtime_sec),
  progress_path, append = file.exists(progress_path)
)
message("Done ", Sys.time())
