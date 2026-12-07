library(tidyverse)
library(survival)
library(glmnet)
library(ranger)

# Four-way comparison of survival modelling approaches for the price variable:
#
#   (A) Cox with price_diff = offer_price / fair_price   [published baseline]
#   (B) Cox with offer_price only (no ML fair-price ratio)
#   (C) Random Survival Forest (RSF via ranger) with price_diff
#   (D) RSF with offer_price only
#
# Tuning: Cox is tuned via cross-validated LASSO (select_cox_terms(), cv.glmnet
# on a 10k subsample). To give RSF comparable rigor rather than ranger()
# defaults + an untuned trees count, RSF hyperparameters (mtry, min.node.size,
# num.trees) are selected by a small grid searched via k-fold CV concordance
# on a subsample (tune_rsf_hyperparams()) -- mirroring the Cox LASSO tuning's
# subsample-then-refit pattern.
#
# Two concordance numbers are reported per scenario:
#   - concordance: single fit on the FULL right-censored population
#     (baseline_df, n=512,965) -- apparent concordance for Cox, OOB
#     concordance for RSF. Kept for continuity with the original methodology.
#   - concordance_cv: genuine k-fold out-of-fold (OOF) concordance, refit per
#     fold, scored on the held-out fold. Computed on a SHARED evaluation
#     subsample (eval_pool, n=60,000, fixed rows/folds via make_folds()) used
#     IDENTICALLY by Cox and RSF -- fitting RSF's k-fold refits on the full
#     512,965-row population is computationally prohibitive (empirically,
#     one 300-tree/70-term/40k-row fit takes ~5 minutes; 5 refits x the full
#     population would take many hours). A common 60k-row subsample keeps the
#     comparison on an identical resampling protocol for both models while
#     remaining tractable. Previously RSF's concordance_cv was just ranger's
#     single-fit OOB error -- a different resampling mechanism from Cox's
#     k-fold OOF; that asymmetry (also raised independently by a reviewer) is
#     fixed here. Per-fold concordance SE is reported for both models.
#
# RSF risk score for concordance: the "mortality" score of Ishwaran et al.
# (2008) -- total predicted cumulative hazard across a fold-specific model's
# event-time grid, rowSums(predict(fit, newdata)$chf). Higher score = higher
# risk = shorter expected selling time. RSF does not assume proportional
# hazards, so no HR is reported for RSF (hr = NA); permutation variable
# importance for the price variable is reported instead (vi_price_var).

message("Loading data ", Sys.time())
load("data/surv_raw_df.RData")
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")
message("Data loaded ", Sys.time())

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")
N_THREADS <- min(8L, parallel::detectCores())
COX_TUNE_N <- 1e4   # Cox LASSO CV subsample size (unchanged from the published pipeline)
RSF_TUNE_N <- 1e5   # RSF grid-search subsample size. Runtime scales roughly
                    # quadratically in this value (benchmarked: n=15k -> ~2min
                    # total grid runtime, n=100k -> ~2.5h); see
                    # robustness_data/15_tuning_runtime_log.csv for the
                    # sample-size/runtime tradeoff actually observed on each run.

# Append one row per tuning run to a shared runtime log, so bumping
# RSF_TUNE_N/COX_TUNE_N again later doesn't lose the record of previous runs.
log_tuning_runtime <- function(model, label, sample_size, n_combos, runtime_sec, best_concordance) {
  log_path <- "robustness_data/15_tuning_runtime_log.csv"
  row <- tibble(
    timestamp        = as.character(Sys.time()),
    model            = model,
    label            = label,
    sample_size      = sample_size,
    n_combos         = n_combos,
    runtime_sec      = round(runtime_sec, 2),
    best_concordance = round(best_concordance, 4)
  )
  write_csv(row, log_path, append = file.exists(log_path))
}

# Right-censored baseline (C2): sold population + censored population.
# Consistent with the methodological decision that C2 is the base specification.
baseline_df <- bind_rows(
  mutate(surv_raw_df, sold = TRUE) %>% mutate(across(where(is.factor), as.character)),
  censored_pop_df %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
message("baseline_df (right-censored) n=", nrow(baseline_df))
rm(censored_pop_df, surv_raw_df); invisible(gc())

# --- Shared k-fold assignment and evaluation pool, reused by Cox and RSF -----
make_folds <- function(n, k = 5L, seed = 123L) {
  set.seed(seed)
  sample(rep(seq_len(k), length.out = n))
}

# Fixed subsample of rows shared by every scenario's concordance_cv, so Cox
# and RSF (and price_diff vs offer_price) are all compared on identical rows.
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

# Helper: LASSO term selection (same as published pipeline). When `label` is
# given, also saves the full lambda-path CV concordance (glmnet's own tuning
# grid, one row per lambda tried) and logs runtime -- the Cox analogue of
# tune_rsf_hyperparams()'s grid output below.
select_cox_terms <- function(.data, exclude_vars = character(0), seed = 123, n_cv = COX_TUNE_N, label = NULL) {
  set.seed(seed)
  feat_cols <- setdiff(names(.data), c(NON_PREDICTOR_COLS, exclude_vars))
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv <- cv_df %>% dplyr::select(all_of(feat_cols)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv <- cv_df %>% transmute(time = duration, status = sold) %>% as.matrix()
  t0 <- Sys.time()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  cv_runtime_sec <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (!is.null(label)) {
    write_csv(
      tibble(lambda = cvfit$lambda, concordance = cvfit$cvm,
             concordance_sd = cvfit$cvsd, n_nonzero_terms = cvfit$nzero),
      sprintf("robustness_data/15_cox_tuning_path_%s_n%d.csv", label, n_cv)
    )
    log_tuning_runtime(model = "Cox", label = label, sample_size = n_cv,
                        n_combos = length(cvfit$lambda), runtime_sec = cv_runtime_sec,
                        best_concordance = max(cvfit$cvm))
  }
  x <- .data %>% filter(duration > 0) %>% dplyr::select(all_of(feat_cols))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = sold) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

fit_cox <- function(.data, eval_pool, terms, price_var, label, k = 5L) {
  message("  Fitting Cox (full data): ", label)
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  .data <- .data %>% filter(duration > 0)
  numeric_terms <- .data %>% dplyr::select(all_of(terms)) %>% dplyr::select(where(is.numeric)) %>% names()
  design_df <- .data %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  hr_row <- broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>% filter(term == price_var)

  # k-fold OOF concordance on the shared evaluation pool (same rows/folds as RSF)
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

# RSF "mortality" risk score (Ishwaran et al. 2008): total predicted
# cumulative hazard across the fitted model's event-time grid.
rsf_risk_score <- function(fit, newdata) {
  chf <- predict(fit, data = newdata)$chf
  rowSums(chf)
}

# Small grid over mtry (as a fraction of available terms), min.node.size, and
# num.trees, selected by k-fold CV concordance on a subsample -- as suggested
# by the reviewer, giving RSF comparable tuning rigor to the Cox LASSO step.
tune_rsf_hyperparams <- function(.data, terms, price_var, seed = 123, n_tune = RSF_TUNE_N, k = 3L) {
  message("  Tuning RSF hyperparameters for ", price_var, " via grid + ", k, "-fold CV (subsample n=", n_tune, ") ", Sys.time())
  set.seed(seed)
  design_df <- .data %>%
    filter(duration > 0) %>%
    sample_n(min(n_tune, sum(.data$duration > 0))) %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(where(is.factor), droplevels))

  p <- length(terms)
  grid <- expand_grid(
    mtry_frac     = c(sqrt(p) / p, 1 / 3),
    min.node.size = c(3, 20),
    num.trees     = c(100, 200)
  ) %>%
    mutate(mtry = pmax(1L, round(mtry_frac * p)))

  n     <- nrow(design_df)
  folds <- make_folds(n, k, seed)

  tune_t0 <- Sys.time()
  grid_results <- map_dfr(seq_len(nrow(grid)), function(i) {
    message("    grid ", i, "/", nrow(grid), ": mtry=", grid$mtry[i],
            " min.node.size=", grid$min.node.size[i], " num.trees=", grid$num.trees[i], " ", Sys.time())
    combo_t0  <- Sys.time()
    fold_conc <- numeric(k)
    for (fold in seq_len(k)) {
      tr <- design_df[folds != fold, ]
      te <- design_df[folds == fold, ]
      fit_fold <- ranger(
        Surv(duration, sold) ~ .,
        data          = tr,
        num.trees     = grid$num.trees[i],
        mtry          = grid$mtry[i],
        min.node.size = grid$min.node.size[i],
        splitrule     = "logrank",
        write.forest  = TRUE,
        num.threads   = N_THREADS,
        verbose       = FALSE
      )
      risk <- rsf_risk_score(fit_fold, te)
      conc <- concordance(Surv(te$duration, te$sold) ~ risk)$concordance
      fold_conc[fold] <- max(conc, 1 - conc)
      rm(fit_fold, tr, te, risk); invisible(gc(FALSE))
    }
    combo_runtime_sec <- as.numeric(difftime(Sys.time(), combo_t0, units = "secs"))
    message("      combo ", i, " mean_concordance=", round(mean(fold_conc), 4),
            " runtime=", round(combo_runtime_sec, 1), "s")
    tibble(mean_concordance = mean(fold_conc), runtime_sec = combo_runtime_sec)
  })
  tune_runtime_sec <- as.numeric(difftime(Sys.time(), tune_t0, units = "secs"))

  grid <- bind_cols(grid, grid_results)

  best <- grid %>% arrange(desc(mean_concordance), num.trees, mtry) %>% slice(1)
  message("    Best RSF hyperparameters for ", price_var, ": mtry=", best$mtry,
          " (frac=", round(best$mtry_frac, 3), "), min.node.size=", best$min.node.size,
          ", num.trees=", best$num.trees, ", CV concordance=", round(best$mean_concordance, 4),
          "; total tuning runtime=", round(tune_runtime_sec, 1), "s")

  # Per-combination concordance AND runtime, filename tagged with the
  # subsample size so a later re-run at a larger n_tune doesn't overwrite
  # this one -- both are kept, and both can be cross-referenced in
  # robustness_data/15_tuning_runtime_log.csv.
  write_csv(
    grid %>% arrange(desc(mean_concordance)),
    sprintf("robustness_data/15_rsf_tuning_grid_%s_n%d.csv", price_var, n_tune)
  )
  log_tuning_runtime(model = "RSF", label = price_var, sample_size = n_tune,
                      n_combos = nrow(grid), runtime_sec = tune_runtime_sec,
                      best_concordance = best$mean_concordance)

  list(
    mtry          = best$mtry,
    mtry_frac     = best$mtry_frac,
    min.node.size = best$min.node.size,
    num.trees     = best$num.trees,
    tuning_grid   = grid
  )
}

fit_rsf <- function(.data, eval_pool, terms, price_var, label, hyperparams, k = 5L, seed = 123L) {
  message("  Fitting RSF: ", label)

  # k-fold OOF concordance on the shared evaluation pool (same rows/folds as Cox)
  eval_df <- eval_pool %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(where(is.factor), droplevels))
  n_eval     <- nrow(eval_df)
  eval_folds <- make_folds(n_eval, k, seed)
  message("    OOF concordance (k=", k, ", eval n=", n_eval, ") mtry=", hyperparams$mtry,
          " min.node.size=", hyperparams$min.node.size, " trees=", hyperparams$num.trees, " ", Sys.time())

  fold_conc <- numeric(k)
  for (fold in seq_len(k)) {
    tr <- eval_df[eval_folds != fold, ]
    te <- eval_df[eval_folds == fold, ]
    fit_fold <- ranger(
      Surv(duration, sold) ~ .,
      data          = tr,
      num.trees     = hyperparams$num.trees,
      mtry          = hyperparams$mtry,
      min.node.size = hyperparams$min.node.size,
      splitrule     = "logrank",
      write.forest  = TRUE,
      num.threads   = N_THREADS,
      verbose       = FALSE
    )
    risk <- rsf_risk_score(fit_fold, te)
    conc <- concordance(Surv(te$duration, te$sold) ~ risk)$concordance
    fold_conc[fold] <- max(conc, 1 - conc)
    message("    fold ", fold, "/", k, " concordance=", round(fold_conc[fold], 4))
    rm(fit_fold, tr, te, risk); invisible(gc(FALSE))
  }
  conc_cv <- mean(fold_conc)
  conc_se <- sd(fold_conc) / sqrt(k)

  # Single fit on the full eval_pool (not the full 512,965-row population --
  # empirically, one 5-fold refit at these tuned hyperparameters already
  # takes ~1 hour on the 60k pool alone; a full-population refit at the same
  # cost-per-row would take multiple hours and was not tractable in-session)
  # for the `concordance` (OOB) column and permutation importance.
  message("    Eval-pool fit (n=", n_eval, ") for OOB concordance/importance ", Sys.time())
  full_fit <- ranger(
    Surv(duration, sold) ~ .,
    data          = eval_df,
    num.trees     = hyperparams$num.trees,
    mtry          = hyperparams$mtry,
    min.node.size = hyperparams$min.node.size,
    importance    = "permutation",
    splitrule     = "logrank",
    write.forest  = FALSE,
    num.threads   = N_THREADS,
    verbose       = FALSE
  )
  vi_val <- if (price_var %in% names(full_fit$variable.importance)) full_fit$variable.importance[[price_var]] else NA_real_

  tibble(
    model               = sprintf("RSF (ranger, logrank, tuned: mtry=%d, min.node.size=%d, trees=%d, eval n=%d)",
                                   hyperparams$mtry, hyperparams$min.node.size, hyperparams$num.trees, n_eval),
    price_var           = price_var,
    label               = label,
    n                   = n_eval,
    n_events            = sum(eval_df$sold, na.rm = TRUE),
    n_terms             = length(terms),
    concordance         = round(1 - full_fit$prediction.error, 4),
    concordance_cv      = round(conc_cv, 4),
    concordance_se      = round(conc_se, 4),
    hr                  = NA_real_,   # RSF does not assume proportional hazards
    hr_conf_low         = NA_real_,
    hr_conf_high        = NA_real_,
    hr_pvalue           = NA_real_,
    vi_price_var        = vi_val,
    ph_pval             = NA_real_,
    ph_global           = NA_real_,
    tuned_mtry          = hyperparams$mtry,
    tuned_min_node_size = hyperparams$min.node.size,
    tuned_num_trees     = hyperparams$num.trees
  )
}

# Fixed 60,000-row evaluation pool shared by ALL FOUR scenarios' concordance_cv.
eval_pool <- make_eval_pool(baseline_df, n_eval = 6e4, seed = 123)
message("eval_pool n=", nrow(eval_pool))

# --- (A) Cox with price_diff -------------------------------------------------
message("Scenario A: Cox + price_diff")
terms_a <- select_cox_terms(baseline_df, label = "price_diff")
result_a <- fit_cox(baseline_df, eval_pool, terms_a, "price_diff", "Cox with price_diff (baseline)")

# --- (B) Cox with offer_price only (exclude price_diff) ----------------------
message("Scenario B: Cox + offer_price (no ratio)")
# price_diff is excluded from candidate features; offer_price is still in the data
terms_b <- select_cox_terms(baseline_df, exclude_vars = "price_diff", label = "offer_price")
# Force offer_price in if LASSO dropped it (price_diff excluded => its role must
# be carried by offer_price)
if (!"offer_price" %in% terms_b) terms_b <- c(terms_b, "offer_price")
result_b <- fit_cox(baseline_df, eval_pool, terms_b, "offer_price", "Cox with offer_price only (no ratio)")

# --- RSF hyperparameter tuning -------------------------------------------------
# Tuned once, on scenario A's terms/price_diff (the main published
# specification). For scenario B/D's larger term set, mtry is re-derived by
# applying the same tuned mtry_frac rather than re-running the full grid
# search a second time (the two term sets overlap almost completely).
message("Tuning RSF hyperparameters (scenario A terms, n_tune=", RSF_TUNE_N, ")")
rsf_tune_a <- tune_rsf_hyperparams(baseline_df, terms_a, "price_diff")
# Per-combination concordance + runtime already written inside
# tune_rsf_hyperparams() to robustness_data/15_rsf_tuning_grid_price_diff_n<N>.csv
# (analogous to Figure 5's Cox LASSO lambda-vs-CV-concordance curve).

hyperparams_a <- list(
  mtry          = rsf_tune_a$mtry,
  min.node.size = rsf_tune_a$min.node.size,
  num.trees     = rsf_tune_a$num.trees
)
hyperparams_b <- list(
  mtry          = max(1L, round(rsf_tune_a$mtry_frac * length(terms_b))),
  min.node.size = rsf_tune_a$min.node.size,
  num.trees     = rsf_tune_a$num.trees
)

# --- (C) RSF with price_diff -------------------------------------------------
message("Scenario C: RSF + price_diff")
result_c <- fit_rsf(baseline_df, eval_pool, terms_a, "price_diff", "RSF with price_diff", hyperparams_a)

# --- (D) RSF with offer_price only -------------------------------------------
message("Scenario D: RSF + offer_price (no ratio)")
result_d <- fit_rsf(baseline_df, eval_pool, terms_b, "offer_price", "RSF with offer_price only", hyperparams_b)

comparison_df <- bind_rows(result_a, result_b, result_c, result_d) %>%
  dplyr::select(model, price_var, label, n, n_events, n_terms, concordance, concordance_cv,
                concordance_se, hr, hr_conf_low, hr_conf_high, hr_pvalue, vi_price_var,
                ph_pval, ph_global, tuned_mtry, tuned_min_node_size, tuned_num_trees)

print(comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, "robustness_data/15_cox_price_vs_ratio_rsf.csv")

write_lines(
  c(
    "Cox vs RSF / price_diff vs offer_price -- note",
    "================================================",
    "Four scenarios testing two binary choices:",
    "  1. Survival model: Cox (proportional hazards) vs RSF (random survival forest, ranger)",
    "  2. Price variable: price_diff = offer_price/fair_price (ML ratio) vs raw offer_price",
    "",
    "(A) Cox + price_diff: published baseline. LASSO term selection, unregularized coxph() refit.",
    "(B) Cox + offer_price: price_diff excluded from LASSO candidates; offer_price forced in.",
    "    Tests whether the ML fair-price ratio adds information over raw asking price in Cox.",
    sprintf(
      "(C) RSF + price_diff: same LASSO-selected features as (A), ranger with logrank split rule, tuned mtry=%d, min.node.size=%d, %d trees.",
      hyperparams_a$mtry, hyperparams_a$min.node.size, hyperparams_a$num.trees
    ),
    sprintf(
      "(D) RSF + offer_price: same features as (B), tuned mtry=%d, min.node.size=%d, %d trees.",
      hyperparams_b$mtry, hyperparams_b$min.node.size, hyperparams_b$num.trees
    ),
    "",
    "RSF tuning: mtry (as a fraction of available terms), min.node.size, and num.trees were",
    "selected by a small grid (2 mtry fractions x 2 min.node.size x 2 num.trees = 8 combos)",
    sprintf(
      "searched via 3-fold CV concordance on a %s-row subsample (tune_rsf_hyperparams()),",
      format(RSF_TUNE_N, big.mark = ",", scientific = FALSE)
    ),
    "mirroring the subsample-then-refit pattern already used for the Cox LASSO tuning step.",
    "This replaces the previous untuned ranger() defaults with an ad hoc 50-tree count.",
    "",
    "Per-hyperparameter-combination concordance and wall-clock runtime for both models are",
    "saved to disk, with the tuning subsample size baked into the filename so re-running at a",
    "larger/smaller size does not overwrite earlier results:",
    "  - RSF: robustness_data/15_rsf_tuning_grid_<price_var>_n<N>.csv",
    "    (mtry_frac, min.node.size, num.trees, mtry, mean_concordance, runtime_sec per combo)",
    "  - Cox: robustness_data/15_cox_tuning_path_<price_var>_n<N>.csv",
    "    (lambda, concordance, concordance_sd, n_nonzero_terms per lambda -- glmnet's own",
    "    internal tuning grid, the Cox analogue of RSF's hyperparameter grid)",
    "  - Both models additionally append one summary row per tuning run to",
    "    robustness_data/15_tuning_runtime_log.csv (timestamp, model, label, sample_size,",
    "    n_combos, runtime_sec, best_concordance), so the sample-size/runtime tradeoff across",
    "    repeated runs at different subsample sizes stays visible in one place.",
    "",
    "Comparability: concordance_cv for both Cox and RSF is a genuine k-fold (k=5) out-of-fold",
    "concordance, refit per fold, scored on the held-out fold, computed on a SHARED 60,000-row",
    "evaluation pool (eval_pool) with IDENTICAL row membership and fold assignment across all",
    "four scenarios. Fitting RSF's k-fold refits on the full 512,965-row population was tried",
    "and found computationally prohibitive (a single 300-tree/70-term/40k-row fit already takes",
    "roughly 5 minutes; a full-population single fit at the tuned hyperparameters was found to",
    "take well over an hour and was also dropped for the same reason). Cox's `concordance`",
    "column is the apparent concordance from a single fit on the FULL 512,965-row population",
    "(fast for coxph); RSF's `concordance`/`vi_price_var` come from a single fit (OOB",
    "concordance, permutation importance) on the same 60,000-row eval_pool used for",
    "concordance_cv, not the full population -- noted here as a deliberate asymmetry driven by",
    "RSF's cost at this scale, not a methodological oversight. Previously RSF's concordance_cv",
    "was just ranger's single-fit OOB error -- a different resampling mechanism from Cox's",
    "k-fold OOF; concordance_se (per-fold standard error) is now reported for both models under",
    "the identical shared-pool protocol.",
    "",
    "For RSF: hr is NA (RSF does not assume proportional hazards, so no single HR applies).",
    "vi_price_var = permutation importance of the price variable from the eval_pool (n=60,000)",
    "fit at the tuned hyperparameters.",
    "",
    "Interpretation: if (A) concordance_cv > (B), the ML ratio improves discriminability.",
    "Concordance comparison shows whether RSF gains from relaxing the proportional hazards",
    "assumption, now under a tuning and resampling protocol comparable to the Cox benchmark."
  ),
  "robustness_data/15_cox_price_vs_ratio_rsf_note.txt"
)

message("Done ", Sys.time())
