library(tidyverse)
library(survival)
library(glmnet)
library(aorsf)

# Confirmatory single RSF fit on the FULL 512,965-row right-censored
# population, at the hyperparameters tuned in robustness/15_cox_price_vs_ratio_rsf.R
# (grid-searched via 3-fold CV on a 100,000-row subsample there, using ranger).
# Subsample for tuning, then ONE refit at the optimal params on the complete
# sample for the reported number -- never a k-fold refit on the full sample.
#
# Uses aorsf (oblique random survival forest) as the fitting ENGINE instead
# of ranger, at the SAME tuned mtry/min.node.size/num.trees -- not a re-tune,
# just a different, dramatically more tractable implementation for this one
# full-population confirmatory step. Five attempts with ranger (importance=
# "permutation" 8-thread: ~7h OOM; write.forest=TRUE 4-thread: ~17h OOM;
# concurrent run: ~7h OOM; write.forest=FALSE solo 4-thread: ~19h OOM;
# write.forest=FALSE solo 3-thread: ~19h OOM) all failed to complete,
# totaling ~50h of wasted compute, with RSS climbing unboundedly past 20GB
# regardless of thread count or write.forest/importance settings. A
# benchmark of aorsf at these exact hyperparameters showed flat ~4-6GB RSS
# from n=20,000 up to n=200,000 and a runtime extrapolating to ~25-35 min at
# the full population -- a fundamentally different (and far more memory-
# efficient) C++ implementation, not merely a parameter tweak.
#
# Caveat: aorsf fits an OBLIQUE random survival forest (linear combinations
# of predictors at each split), not the axis-aligned splits ranger/logrank
# uses elsewhere in this analysis (script 15's tuning grid, the 60,000-row
# eval_pool fits, Table 5). This confirmatory full-population number is
# therefore not from the identical model family being confirmed -- only a
# practical substitute used because the axis-aligned engine could not
# complete at this n on this machine. Scoped to this script (and script 23)
# only; the rest of the RSF analysis remains ranger/logrank as published.
#
# Usage: Rscript robustness/22_rsf_full_population_fit.R [price_diff|offer_price]
# (defaults to price_diff). Does NOT touch robustness/15_cox_price_vs_ratio_rsf.csv
# or any other existing robustness output; writes only robustness_data/22_*.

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
message("  n_terms=", length(terms_v))

# Read the tuned hyperparameters for this scenario from script 15's output
# (tuned via ranger's grid search -- reused here as aorsf's hyperparameters).
comparison_path <- "robustness_data/15_cox_price_vs_ratio_rsf.csv"
stopifnot(file.exists(comparison_path))
label_pattern <- if (PRICE_VAR == "price_diff") "RSF with price_diff" else "RSF with offer_price"
tuned_row <- read_csv(comparison_path, show_col_types = FALSE) %>%
  filter(str_detect(label, fixed(label_pattern)))
stopifnot(nrow(tuned_row) == 1)
mtry          <- tuned_row$tuned_mtry
min_node_size <- tuned_row$tuned_min_node_size
num_trees     <- tuned_row$tuned_num_trees
message("Using tuned hyperparameters from script 15: mtry=", mtry,
        " min.node.size=", min_node_size, " num.trees=", num_trees)

# aorsf requires duration > 0 and does not accept logical-typed columns.
# sold stays logical -- aorsf/Surv() handles it correctly as the status
# variable, and converting it to factor breaks sum(design_df$sold) below.
design_df <- baseline_df %>%
  filter(duration > 0) %>%
  dplyr::select(all_of(terms_v), duration, sold) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  mutate(across(where(is.logical) & !any_of("sold"), as.factor))
rm(baseline_df); invisible(gc())

message("Fitting aorsf on FULL population (n=", nrow(design_df), ") num.threads=", N_THREADS, " ", Sys.time())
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

result <- tibble(
  price_var       = PRICE_VAR,
  n               = nrow(design_df),
  n_events        = sum(design_df$sold, na.rm = TRUE),
  n_terms         = length(terms_v),
  mtry            = mtry,
  min_node_size   = min_node_size,
  num_trees       = num_trees,
  num_threads     = N_THREADS,
  engine          = "aorsf",
  concordance_oob = round(concordance_oob, 4),
  runtime_sec     = round(runtime_sec, 2)
)
print(result)

dir.create("robustness_data", showWarnings = FALSE)
out_path <- sprintf("robustness_data/22_rsf_full_population_fit_%s.csv", PRICE_VAR)
write_csv(result, out_path)
message("Saved ", out_path)

write_lines(
  c(
    "RSF full-population confirmatory fit -- note",
    "==============================================",
    sprintf("Single aorsf::orsf() fit on the full right-censored population (n=%d), price_var=%s,",
            nrow(design_df), PRICE_VAR),
    "at the hyperparameters tuned in robustness/15_cox_price_vs_ratio_rsf.R (ranger, 3-fold CV",
    "grid search on a 100,000-row subsample).",
    "",
    "Fills the asymmetry noted in script 15: there, RSF's `concordance`/`vi_price_var` came",
    "from a single fit on the 60,000-row eval_pool, not the full population.",
    "",
    "Engine note: five attempts with ranger (the axis-aligned engine used everywhere else in",
    "this analysis) all OOM'd without completing, totaling ~50h of wasted compute across",
    "different thread counts and write.forest/importance settings. Switched to aorsf (oblique",
    "random survival forest) for this full-population confirmatory step only -- same tuned",
    "mtry/min.node.size/num.trees, different (far more memory-efficient) C++ implementation.",
    "This is NOT the identical model family as the rest of the RSF analysis (oblique vs",
    "axis-aligned splits); it is a practical substitute used because ranger could not complete",
    "at this n on this machine, not a re-tuned or re-validated alternative model.",
    "",
    sprintf("concordance_oob = %s (aorsf's out-of-bag Harrell's C-statistic on the full population).",
            result$concordance_oob),
    sprintf("Runtime: %.1f minutes.", runtime_sec / 60)
  ),
  sprintf("robustness_data/22_rsf_full_population_fit_%s_note.txt", PRICE_VAR)
)

message("Done ", Sys.time())
