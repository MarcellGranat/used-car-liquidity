library(tidyverse)
library(tidymodels)
library(survival)
library(glmnet)
library(kknn)
library(kernlab)
library(randomForest)
library(nnet)
library(xgboost)

# 17_ensemble_rightcensored.R
# ============================
# Ensemble ML robustness check: true all-model ensemble (7 models) for fair-
# price prediction, replacing the previous 2-model (XGBoost + ranger) average.
#
# Ensemble: simple average of normalized-log-price predictions from all 7
#   models used in the article's benchmark (08_ensemble_benchmark.R):
#   boost_tree (XGBoost), lm, mlp (nnet), nearest_neighbor (kknn),
#   rand_forest (randomForest), svm (kernlab), tree (rpart).
#   Each model is re-fitted on the full preprocessed training data
#   (juice(rec_prep)) using the best hyperparameters from *_tune.RData.
#   For XGBoost, boost_rec (step_dummy) is applied on top; all others use rec.
#
# Survival model: right-censored Cox (same as C2 baseline) with LASSO term
# selection and unregularized coxph() refit.
#
# SOLD population: ensemble fair prices joined to surv_raw_df by id.
# CENSORED population: KNN fair prices from censored_pop_knn_df.rds (saved by
#   script 16). This isolates the ML-model-choice effect for the sold pop.
#
# Outputs: robustness_data/17_ensemble_rightcensored.csv

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

message("Loading data ", Sys.time())
load("data/setup.RData")                   # training_df, rec, rec_prep, boost_rec, df
load("data/boost_tree_tune.RData")         # boost_tree_spec, boost_tree_tune
load("data/lm_tune.RData")                 # lm_spec, lm_tune
load("data/mlp_tune.RData")               # mlp_spec, mlp_tune
load("data/nearest_neighbor_tune.RData")   # nearest_neighbor_spec, nearest_neighbor_tune
load("data/rand_forest_tune.RData")        # rand_forest_spec, rand_forest_tune
load("data/svm_tune.RData")               # svm_spec, svm_tune
load("data/tree_tune.RData")              # tree_spec, tree_tune
load("data/surv_raw_df.RData")            # surv_raw_df (sold population, KNN fair prices)
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")
message("Data loaded ", Sys.time())

LOG_PRICE_MEAN <- mean(log(training_df$price))
LOG_PRICE_SD   <- sd(log(training_df$price))

# ---------------------------------------------------------------------------
# 1. Fit all 7 models and predict on the sold population (df)
# ---------------------------------------------------------------------------
baked_training <- juice(rec_prep)
baked_df       <- bake(rec_prep, df)

MODEL_LIST <- list(
  boost_tree       = list(spec = boost_tree_spec,      tune = boost_tree_tune,      use_boost_rec = TRUE),
  lm               = list(spec = lm_spec,              tune = lm_tune,              use_boost_rec = FALSE),
  mlp              = list(spec = mlp_spec,             tune = mlp_tune,             use_boost_rec = FALSE),
  nearest_neighbor = list(spec = nearest_neighbor_spec, tune = nearest_neighbor_tune, use_boost_rec = FALSE),
  rand_forest      = list(spec = rand_forest_spec,     tune = rand_forest_tune,     use_boost_rec = FALSE),
  svm              = list(spec = svm_spec,             tune = svm_tune,             use_boost_rec = FALSE),
  tree             = list(spec = tree_spec,            tune = tree_tune,            use_boost_rec = FALSE)
)

pred_sum <- numeric(nrow(baked_df))
for (model_name in names(MODEL_LIST)) {
  m        <- MODEL_LIST[[model_name]]
  best_p   <- select_best(m$tune, metric = "rsq")
  recipe_u <- if (m$use_boost_rec) boost_rec else rec
  wf_final <- workflow() %>%
    add_recipe(recipe_u) %>%
    add_model(m$spec) %>%
    finalize_workflow(best_p)
  message("Fitting ", model_name, " ", Sys.time())
  fitted <- parsnip::fit(wf_final, baked_training)
  message("Predicting ", model_name, " ", Sys.time())
  pred_sum <- pred_sum + predict(fitted, new_data = baked_df)$.pred
  rm(fitted); invisible(gc())
}
pred_ens_df <- pred_sum / length(MODEL_LIST)
rm(baked_training, pred_sum); invisible(gc())

# ---------------------------------------------------------------------------
# 2. Compute ensemble fair prices for the SOLD population
# ---------------------------------------------------------------------------
fair_price_ens_df <- df %>%
  select(id) %>%
  mutate(
    fair_price_ens = exp(pred_ens_df * LOG_PRICE_SD + LOG_PRICE_MEAN)
  )

cat("Ensemble fair_price summary (sold):\n")
print(summary(fair_price_ens_df$fair_price_ens))
rm(baked_df, pred_ens_df); invisible(gc())

# ---------------------------------------------------------------------------
# 4. Build the right-censored survival dataset with ensemble fair prices
# ---------------------------------------------------------------------------
surv_ens_sold_df <- surv_raw_df %>%
  select(-fair_price, -price_diff) %>%
  inner_join(fair_price_ens_df, by = "id") %>%
  mutate(
    fair_price = fair_price_ens,
    price_diff = offer_price / fair_price,
    sold       = TRUE
  ) %>%
  select(-fair_price_ens)

cat("Sold rows with ensemble fair_price: n=", nrow(surv_ens_sold_df), "\n")
rm(fair_price_ens_df); invisible(gc())

rc_ens_df <- bind_rows(
  surv_ens_sold_df %>% mutate(across(where(is.factor), as.character)),
  censored_pop_df  %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na() %>%
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  filter(duration > 0)

cat("Right-censored df with ensemble fair prices: n=", nrow(rc_ens_df), "\n")
rm(surv_ens_sold_df); invisible(gc())

# ---------------------------------------------------------------------------
# 5. LASSO term selection and Cox fit
# ---------------------------------------------------------------------------
select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv <- cv_df %>%
    transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y <- .data %>% filter(duration > 0) %>%
    transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

message("LASSO term selection for ensemble RC ", Sys.time())
cox_terms_ens <- select_cox_terms(rc_ens_df)
cat("Selected", length(cox_terms_ens), "terms\n")

oos_concordance_cox <- function(.data, terms, k = 5L, seed = 123L) {
  set.seed(seed)
  df    <- .data %>% filter(duration > 0)
  n     <- nrow(df)
  folds <- sample(rep(seq_len(k), length.out = n))
  num_t <- df %>% select(all_of(terms)) %>% select(where(is.numeric)) %>% names()
  oof_lp <- numeric(n)
  for (fold in seq_len(k)) {
    tr <- df[folds != fold, ]
    te <- df[folds == fold, ]
    ctrs <- setNames(sapply(num_t, function(v) mean(tr[[v]], na.rm = TRUE)), num_t)
    sds  <- setNames(sapply(num_t, function(v) sd(tr[[v]],   na.rm = TRUE)), num_t)
    tr_d <- tr %>% select(all_of(terms), duration, sold)
    te_d <- te %>% select(all_of(terms), duration, sold)
    for (v in num_t) { tr_d[[v]] <- (tr_d[[v]] - ctrs[[v]]) / sds[[v]]; te_d[[v]] <- (te_d[[v]] - ctrs[[v]]) / sds[[v]] }
    oof_lp[folds == fold] <- predict(coxph(Surv(duration, sold) ~ ., data = tr_d), newdata = te_d, type = "lp")
  }
  conc <- concordance(Surv(df$duration, df$sold) ~ oof_lp)$concordance
  max(conc, 1 - conc)
}

message("Fitting Cox: ensemble + right-censored ", Sys.time())
design_df <- dplyr::select(rc_ens_df, all_of(cox_terms_ens), duration, sold) %>%
  mutate(across(where(is.numeric) & !any_of(c("duration", "sold")), ~ as.numeric(scale(.))))
fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
message("Cox done; OOS concordance ", Sys.time())
conc_oos  <- oos_concordance_cox(rc_ens_df, cox_terms_ens)
ph        <- tryCatch(cox.zph(fit), error = function(e) NULL)
ph_price  <- if (!is.null(ph)) ph$table["price_diff", "p"] else NA_real_
ph_global <- if (!is.null(ph)) ph$table["GLOBAL",     "p"] else NA_real_
message("OOS concordance done ", Sys.time())

hr_row <- broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
  filter(term == "price_diff")

result_df <- tibble(
  scenario    = "All-model ensemble (7 models, right-censored)",
  n           = fit$n, n_events = fit$nevent,
  n_terms     = length(cox_terms_ens),
  hr_per_1sd  = hr_row$estimate,
  se          = hr_row$std.error,
  conf.low    = hr_row$conf.low,
  conf.high   = hr_row$conf.high,
  p.value     = hr_row$p.value,
  concordance = conc_oos,
  ph_pval     = ph_price,
  ph_global   = ph_global
)

print(result_df)

# ---------------------------------------------------------------------------
# 6. Save results
# ---------------------------------------------------------------------------
dir.create("robustness_data", showWarnings = FALSE)
write_csv(result_df, "robustness_data/17_ensemble_rightcensored.csv")

write_lines(
  c(
    "Ensemble ML robustness (right-censored baseline) -- note",
    "==========================================================",
    "Ensemble: simple average of normalized-log-price predictions from all 7",
    "  models used in the article's benchmark (08_ensemble_benchmark.R):",
    "  boost_tree (XGBoost), lm, mlp (nnet), nearest_neighbor (kknn),",
    "  rand_forest (randomForest), svm (kernlab), tree (rpart).",
    "Each model re-fitted on full preprocessed training data (juice(rec_prep),",
    "  n=85,169) with best hyperparameters from *_tune.RData (select_best rsq).",
    "XGBoost uses boost_rec (step_dummy); all other models use rec (0 steps).",
    "Averaging on the normalized log-price scale; back-transformed via",
    "  exp(pred * LOG_PRICE_SD + LOG_PRICE_MEAN).",
    "Sold population: ensemble fair prices joined to surv_raw_df by id.",
    "Censored population: KNN fair prices from censored_pop_knn_df.rds",
    "  (identical to C2 / 01_02_censoring_and_delisting.R).",
    "Cox: LASSO term selection (cv.glmnet, C-index, 1-SE rule, n_cv=10k,",
    "  seed=123), then unregularized coxph() refit; numeric covariates",
    "  standardized; concordance = Harrell's C from coxph().",
    "Interpretation: if HR for 7-model ensemble ≈ HR for XGBoost-only (C2),",
    "  the price-deviation signal is robust to the choice of ML predictor."
  ),
  "robustness_data/17_ensemble_rightcensored_note.txt"
)

message("Saved robustness_data/17_ensemble_rightcensored.csv")
message("Done ", Sys.time())
