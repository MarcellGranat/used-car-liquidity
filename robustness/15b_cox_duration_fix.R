library(tidyverse)
library(survival)
library(glmnet)

# Targeted fix: robustness/15_cox_price_vs_ratio_rsf.R's Cox fit included
# duration==0 rows (same-day sales, ~5.8%), unlike codes_1/survival_model.R's
# main published Cox model. Re-running all of script 15 to fix this would
# re-trigger its ~4.7h ranger RSF tuning grid for no reason -- the RSF rows
# are already correct (computed separately via aorsf in scripts 22-26 and
# patched into the CSV). This script only re-fits the two Cox scenarios
# (price_diff baseline, offer_price) with duration>0 and patches just the
# Cox rows of robustness_data/15_cox_price_vs_ratio_rsf.csv, leaving the RSF
# rows untouched.
#
# concordance_cv for Cox is UNCHANGED by this fix: it's computed on eval_pool,
# which already filtered duration>0 via make_eval_pool() before this fix
# existed. Only concordance (apparent, full-sample fit), n, n_events, and HR
# change.

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")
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
message("baseline_df (right-censored) n=", nrow(baseline_df))
rm(censored_pop_df, surv_raw_df); invisible(gc())

make_folds <- function(n, k = 5L, seed = 123L) {
  set.seed(seed)
  sample(rep(seq_len(k), length.out = n))
}
make_eval_pool <- function(.data, n_eval = 6e4, seed = 123L) {
  set.seed(seed)
  .data %>% filter(duration > 0) %>% sample_n(min(n_eval, sum(.data$duration > 0)))
}
oos_concordance_cox <- function(eval_df, terms, k = 5L, seed = 123L) {
  n     <- nrow(eval_df)
  folds <- make_folds(n, k, seed)
  num_t <- eval_df %>% dplyr::select(all_of(terms)) %>% dplyr::select(where(is.numeric)) %>% names()
  oof_lp    <- numeric(n)
  fold_conc <- numeric(k)
  for (fold in seq_len(k)) {
    tr <- eval_df[folds != fold, ]
    te <- eval_df[folds == fold, ]
    ctrs <- setNames(sapply(num_t, function(v) mean(tr[[v]], na.rm = TRUE)), num_t)
    sds  <- setNames(sapply(num_t, function(v) sd(tr[[v]],   na.rm = TRUE)), num_t)
    tr_d <- tr %>% dplyr::select(all_of(terms), duration, sold)
    te_d <- te %>% dplyr::select(all_of(terms), duration, sold)
    for (v in num_t) { tr_d[[v]] <- (tr_d[[v]] - ctrs[[v]]) / sds[[v]]; te_d[[v]] <- (te_d[[v]] - ctrs[[v]]) / sds[[v]] }
    lp_fold <- predict(coxph(Surv(duration, sold) ~ ., data = tr_d), newdata = te_d, type = "lp")
    oof_lp[folds == fold] <- lp_fold
    conc_fold <- concordance(Surv(te_d$duration, te_d$sold) ~ lp_fold)$concordance
    fold_conc[fold] <- max(conc_fold, 1 - conc_fold)
  }
  conc <- concordance(Surv(eval_df$duration, eval_df$sold) ~ oof_lp)$concordance
  list(
    concordance      = max(conc, 1 - conc),
    concordance_se   = sd(fold_conc) / sqrt(k),
    fold_concordance = fold_conc
  )
}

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

fit_cox <- function(.data, eval_pool, terms, price_var, label, k = 5L) {
  message("  Fitting Cox (full data, duration>0): ", label)
  .data <- .data %>% filter(duration > 0)
  numeric_terms <- .data %>% dplyr::select(all_of(terms)) %>% dplyr::select(where(is.numeric)) %>% names()
  design_df <- .data %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  hr_row <- broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>% filter(term == price_var)

  message("    OOS concordance (k=", k, ", eval n=", nrow(eval_pool), ") ", Sys.time())
  cv_res <- oos_concordance_cox(eval_pool %>% dplyr::select(all_of(terms), duration, sold), terms, k = k)

  ph        <- tryCatch(cox.zph(fit), error = function(e) NULL)
  ph_price  <- if (!is.null(ph) && "price_diff" %in% rownames(ph$table)) ph$table["price_diff", "p"] else NA_real_
  ph_global <- if (!is.null(ph)) ph$table["GLOBAL",     "p"] else NA_real_
  tibble(
    model               = "Cox (coxph)",
    price_var           = price_var,
    label               = label,
    n                   = fit$n,
    n_events            = fit$nevent,
    n_terms             = length(terms),
    concordance         = round(fit$concordance["concordance"], 4),
    concordance_cv      = round(cv_res$concordance, 4),
    concordance_se      = round(cv_res$concordance_se, 4),
    hr                  = if (nrow(hr_row) == 1) hr_row$estimate   else NA_real_,
    hr_conf_low         = if (nrow(hr_row) == 1) hr_row$conf.low   else NA_real_,
    hr_conf_high        = if (nrow(hr_row) == 1) hr_row$conf.high  else NA_real_,
    hr_pvalue           = if (nrow(hr_row) == 1) hr_row$p.value    else NA_real_,
    vi_price_var        = NA_real_,
    ph_pval             = ph_price,
    ph_global           = ph_global,
    tuned_mtry          = NA_integer_,
    tuned_min_node_size = NA_integer_,
    tuned_num_trees     = NA_integer_
  )
}

eval_pool <- make_eval_pool(baseline_df, n_eval = 6e4, seed = 123)
message("eval_pool n=", nrow(eval_pool))

message("Scenario A: Cox + price_diff")
terms_a <- select_cox_terms(baseline_df)
result_a <- fit_cox(baseline_df, eval_pool, terms_a, "price_diff", "Cox with price_diff (baseline)")

message("Scenario B: Cox + offer_price (no ratio)")
terms_b <- select_cox_terms(baseline_df, exclude_vars = "price_diff")
if (!"offer_price" %in% terms_b) terms_b <- c(terms_b, "offer_price")
result_b <- fit_cox(baseline_df, eval_pool, terms_b, "offer_price", "Cox with offer_price only (no ratio)")

print(bind_rows(result_a, result_b))

# --- Patch only the Cox rows of the existing CSV; leave RSF rows untouched ---
existing <- read_csv("robustness_data/15_cox_price_vs_ratio_rsf.csv", show_col_types = FALSE)
cox_rows_new <- bind_rows(result_a, result_b)

patched <- existing %>%
  rows_update(cox_rows_new, by = c("model", "price_var", "label"), unmatched = "ignore")

write_csv(patched, "robustness_data/15_cox_price_vs_ratio_rsf.csv")
message("Patched Cox rows in robustness_data/15_cox_price_vs_ratio_rsf.csv")
print(patched %>% select(model, price_var, label, n, n_events, concordance, concordance_cv, hr))

message("Done ", Sys.time())
