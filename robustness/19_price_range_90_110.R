library(tidyverse)
library(survival)
library(glmnet)

# R1/R2: Cox and RSF fitted on the 5th–95th percentile of price_diff.
# Matches the article's trimming approach: removes the 5% most extreme
# underpriced and overpriced observations. Tests whether the price effect
# is stable after removing tail observations with potentially different dynamics.
#
# RSF hyperparameters (mtry, min.node.size, num.trees) are NOT re-tuned here.
# range_df is a subset of the same baseline_df tuned in
# robustness/15_cox_price_vs_ratio_rsf.R, so R2 reuses the mtry fraction,
# min.node.size and num.trees selected there for the "RSF with price_diff"
# scenario, rescaling mtry to this script's (slightly smaller) term set
# rather than re-running the expensive grid search a second time.

message("Loading data ", Sys.time())
load("data/surv_raw_df.RData")
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")
message("Data loaded ", Sys.time())

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

baseline_df <- bind_rows(
  mutate(surv_raw_df, sold = TRUE) %>% mutate(across(where(is.factor), as.character)),
  censored_pop_df %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
message("baseline_df n=", nrow(baseline_df))
rm(censored_pop_df); invisible(gc())

q05      <- quantile(baseline_df$price_diff, 0.05)
q95      <- quantile(baseline_df$price_diff, 0.95)
range_df <- baseline_df %>%
  filter(price_diff >= q05, price_diff <= q95) %>%
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  filter(duration > 0)
message(sprintf("range_df (5-95pct: %.3f–%.3f) n=%d  events=%d", q05, q95, nrow(range_df), sum(range_df$sold)))

# ── Helpers ────────────────────────────────────────────────────────────────────
select_cox_terms <- function(.data, seed = 123L, n_cv = 1e4) {
  set.seed(seed)
  feat_cols <- setdiff(names(.data), NON_PREDICTOR_COLS)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv  <- cv_df %>% dplyr::select(all_of(feat_cols)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv  <- cv_df %>% transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% dplyr::select(all_of(feat_cols))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se) %>% broom::tidy() %>% pull(term)
}

oos_concordance_cox <- function(.data, terms, k = 5L, seed = 123L) {
  set.seed(seed)
  df    <- .data %>% filter(duration > 0)
  n     <- nrow(df)
  folds <- sample(rep(seq_len(k), length.out = n))
  num_t <- df %>% dplyr::select(all_of(terms)) %>% dplyr::select(where(is.numeric)) %>% names()
  oof_lp <- numeric(n)
  for (fold in seq_len(k)) {
    tr <- df[folds != fold, ]
    te <- df[folds == fold, ]
    ctrs <- setNames(sapply(num_t, function(v) mean(tr[[v]], na.rm = TRUE)), num_t)
    sds  <- setNames(sapply(num_t, function(v) sd(tr[[v]],   na.rm = TRUE)), num_t)
    tr_d <- tr %>% dplyr::select(all_of(terms), duration, sold)
    te_d <- te %>% dplyr::select(all_of(terms), duration, sold)
    for (v in num_t) {
      tr_d[[v]] <- (tr_d[[v]] - ctrs[[v]]) / sds[[v]]
      te_d[[v]] <- (te_d[[v]] - ctrs[[v]]) / sds[[v]]
    }
    oof_lp[folds == fold] <- predict(
      coxph(Surv(duration, sold) ~ ., data = tr_d), newdata = te_d, type = "lp"
    )
  }
  conc <- concordance(Surv(df$duration, df$sold) ~ oof_lp)$concordance
  max(conc, 1 - conc)
}

# ── R1: Cox ───────────────────────────────────────────────────────────────────
message("R1: selecting LASSO terms on 5-95pct range ", Sys.time())
terms_r <- select_cox_terms(range_df)
message("  n_terms=", length(terms_r))

num_r <- range_df %>% dplyr::select(all_of(terms_r)) %>% dplyr::select(where(is.numeric)) %>% names()
design_r <- range_df %>%
  dplyr::select(all_of(terms_r), duration, sold) %>%
  mutate(across(all_of(num_r), ~ as.numeric(scale(.))))

message("R1: fitting Cox (5-95pct range subset) ", Sys.time())
cox_r <- coxph(Surv(duration, sold) ~ ., data = design_r)
message("  concordance=", round(cox_r$concordance["concordance"], 4))

message("R1: OOS concordance (k=5) ", Sys.time())
conc_r <- oos_concordance_cox(range_df, terms_r)
message("  OOS concordance=", round(conc_r, 4))

hr_row_r  <- broom::tidy(cox_r, conf.int = TRUE, exponentiate = TRUE) %>% filter(term == "price_diff")
ph_r      <- tryCatch(cox.zph(cox_r), error = function(e) NULL)
ph_price_r  <- if (!is.null(ph_r) && "price_diff" %in% rownames(ph_r$table)) ph_r$table["price_diff", "p"] else NA_real_
ph_global_r <- if (!is.null(ph_r)) ph_r$table["GLOBAL", "p"] else NA_real_

result_r1 <- tibble(
  scenario       = "Cox price_diff 5-95pct",
  model          = "Cox",
  price_var      = "price_diff",
  n              = cox_r$n,
  n_events       = cox_r$nevent,
  n_terms        = length(terms_r),
  concordance    = round(cox_r$concordance["concordance"], 4),
  concordance_cv = round(conc_r, 4),
  hr_per_1sd     = if (nrow(hr_row_r) == 1) hr_row_r$estimate else NA_real_,
  ph_pval        = ph_price_r,
  ph_global      = ph_global_r
)
message("R1 done")

# ── R2: RSF -- read from robustness/23_rsf_range_full_fit.R's output ────────
# R2 no longer refits its own RSF here. That script (aorsf, not ranger) fits
# directly on the FULL range_df at hyperparameters tuned on the full sample
# (robustness/25_aorsf_range_full_population_tuning.R), which is strictly
# better than this script's old subsampled ranger fit, and the same forest
# is also reused by robustness/20_redraw_figures.R's Figure 7 -- fitting a
# second, separate RSF here would just be redundant (and would silently
# overwrite that better result if this script ran after it).
message("R2: reading full-range aorsf fit from script 23 ", Sys.time())
r2_fit <- read_csv("robustness_data/23_rsf_range_full_fit.csv", show_col_types = FALSE)
stopifnot(nrow(r2_fit) == 1)
result_r2 <- tibble(
  scenario            = "RSF price_diff 5-95pct",
  model               = sprintf("RSF (%s, oblique)", r2_fit$engine),
  price_var           = "price_diff",
  n                   = r2_fit$n,
  n_events            = r2_fit$n_events,
  n_terms             = r2_fit$n_terms,
  concordance         = r2_fit$concordance_oob,
  concordance_cv      = r2_fit$concordance_oob,
  hr_per_1sd          = NA_real_,
  ph_pval             = NA_real_,
  ph_global           = NA_real_,
  tuned_mtry          = r2_fit$mtry,
  tuned_min_node_size = r2_fit$min_node_size,
  tuned_num_trees     = r2_fit$num_trees
)
message("R2 done (from script 23)")

result_df <- bind_rows(result_r1, result_r2)
print(result_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(result_df, "robustness_data/19_price_range_90_110.csv")
message("Saved robustness_data/19_price_range_90_110.csv")
message("Done ", Sys.time())
