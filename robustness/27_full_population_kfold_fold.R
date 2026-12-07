library(tidyverse)
library(survival)
library(glmnet)
library(aorsf)

# Genuine 5-fold out-of-fold concordance for BOTH Cox and RSF, computed on
# the FULL analysis population (not the 60,000-row eval_pool used by
# robustness/15_cox_price_vs_ratio_rsf.R and robustness/26_aorsf_eval_pool_refit.R).
#
# That 60k eval_pool was sized for ranger, where a single tuned fit on 40k
# rows already took ~5 minutes and a full-population refit was judged
# computationally prohibitive (many hours for 5 folds). After switching the
# RSF engine to aorsf, a single full-population fit at the tuned
# hyperparameters takes ~10-11 minutes (see robustness_data/22_*,
# robustness_data/23_rsf_range_full_fit.csv), making true full-population
# k-fold CV tractable (~30-45 min per scenario for RSF alone). This script
# redoes the comparison on the complete population instead of the 60k
# subsample, for the three scenarios that need an RSF concordance in Table 5:
# price_diff (S1), offer_price (M2), and the 5-95th percentile price range (M3).
#
# One (scenario, fold) pair per process invocation -- process isolation, same
# pattern as robustness/24b_*.R / 25b_*.R -- so a crash on one fold does not
# lose completed folds. Run via the bash loop in robustness/27_run_all.sh.
#
# Usage: Rscript robustness/27_full_population_kfold_fold.R <scenario> <fold>
#   scenario: price_diff | offer_price | range
#   fold: 1..5

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")
N_THREADS <- min(4L, parallel::detectCores())
K <- 5L

args     <- commandArgs(trailingOnly = TRUE)
SCENARIO <- args[1]
FOLD     <- as.integer(args[2])
stopifnot(SCENARIO %in% c("price_diff", "offer_price", "range"), FOLD %in% 1:K)
message("SCENARIO=", SCENARIO, " FOLD=", FOLD, " ", Sys.time())

out_path <- sprintf("robustness_data/27_foldpreds_%s_fold%d.csv", SCENARIO, FOLD)
if (file.exists(out_path)) {
  message("Already done: ", out_path, " -- skipping")
  quit(save = "no", status = 0)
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
message("baseline_df n=", nrow(baseline_df))

select_cox_terms <- function(.data, exclude_vars = character(0), seed = 123, n_cv = 1e4) {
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

if (SCENARIO == "price_diff") {
  full_df   <- baseline_df %>% filter(duration > 0)
  terms_v   <- select_cox_terms(baseline_df)
  tuned     <- read_csv("robustness_data/24_aorsf_full_population_best_price_diff.csv", show_col_types = FALSE)
} else if (SCENARIO == "offer_price") {
  full_df   <- baseline_df %>% filter(duration > 0)
  terms_v   <- select_cox_terms(baseline_df, exclude_vars = "price_diff")
  if (!"offer_price" %in% terms_v) terms_v <- c(terms_v, "offer_price")
  tuned     <- read_csv("robustness_data/24_aorsf_full_population_best_offer_price.csv", show_col_types = FALSE)
} else {
  q05     <- quantile(baseline_df$price_diff, 0.05)
  q95     <- quantile(baseline_df$price_diff, 0.95)
  full_df <- baseline_df %>% filter(price_diff >= q05, price_diff <= q95, duration > 0)
  terms_v <- select_cox_terms(full_df)
  tuned   <- read_csv("robustness_data/25_aorsf_range_full_population_best.csv", show_col_types = FALSE)
}
message("full_df n=", nrow(full_df), " n_terms=", length(terms_v))

mtry          <- tuned$mtry
min_node_size <- tuned$min_node_size
num_trees     <- tuned$num_trees
message("Tuned hyperparameters: mtry=", mtry, " min.node.size=", min_node_size, " num.trees=", num_trees)

design_df <- full_df %>%
  dplyr::select(id, all_of(terms_v), duration, sold) %>%
  mutate(across(where(is.factor), droplevels))

n <- nrow(design_df)
set.seed(123)
folds <- sample(rep(seq_len(K), length.out = n))

tr <- design_df[folds != FOLD, ]
te <- design_df[folds == FOLD, ]
message("fold ", FOLD, "/", K, " tr n=", nrow(tr), " te n=", nrow(te), " ", Sys.time())

# --- Cox fold fit (standardized numeric terms, matching oos_concordance_cox) --
num_t <- tr %>% dplyr::select(all_of(terms_v)) %>% dplyr::select(where(is.numeric)) %>% names()
ctrs  <- setNames(sapply(num_t, function(v) mean(tr[[v]], na.rm = TRUE)), num_t)
sds   <- setNames(sapply(num_t, function(v) sd(tr[[v]],   na.rm = TRUE)), num_t)
tr_d  <- tr %>% dplyr::select(all_of(terms_v), duration, sold)
te_d  <- te %>% dplyr::select(all_of(terms_v), duration, sold)
for (v in num_t) { tr_d[[v]] <- (tr_d[[v]] - ctrs[[v]]) / sds[[v]]; te_d[[v]] <- (te_d[[v]] - ctrs[[v]]) / sds[[v]] }
message("  fitting Cox fold ", Sys.time())
lp_cox <- predict(coxph(Surv(duration, sold) ~ ., data = tr_d), newdata = te_d, type = "lp")

# --- RSF (aorsf) fold fit -------------------------------------------------
tr_rsf <- tr %>% dplyr::select(all_of(terms_v), duration, sold) %>%
  mutate(across(where(is.logical) & !any_of("sold"), as.factor))
te_rsf <- te %>% dplyr::select(all_of(terms_v), duration, sold) %>%
  mutate(across(where(is.logical) & !any_of("sold"), as.factor)) %>%
  mutate(across(where(is.factor), ~ factor(as.character(.x), levels = levels(tr_rsf[[cur_column()]]))))
message("  fitting RSF fold ", Sys.time())
fit_rsf <- orsf(
  data             = tr_rsf,
  formula          = Surv(duration, sold) ~ .,
  n_tree           = num_trees,
  mtry             = mtry,
  leaf_min_obs     = min_node_size,
  n_thread         = N_THREADS,
  importance       = "none",
  attach_data      = FALSE,
  verbose_progress = FALSE
)
risk_rsf <- as.numeric(predict(fit_rsf, new_data = te_rsf, pred_type = "mort"))
message("  done ", Sys.time())

result <- tibble(
  scenario = SCENARIO,
  fold     = FOLD,
  id       = te$id,
  duration = te$duration,
  sold     = te$sold,
  lp_cox   = as.numeric(lp_cox),
  risk_rsf = risk_rsf
)
dir.create("robustness_data", showWarnings = FALSE)
write_csv(result, out_path)
message("Wrote ", out_path, " (n=", nrow(result), ")")
