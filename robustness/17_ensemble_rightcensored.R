library(tidyverse)
library(tidymodels)
library(survival)
library(glmnet)
library(ranger)

# 17_ensemble_rightcensored.R
# ============================
# Ensemble ML robustness check: does using an ensemble of ML models to predict
# fair price (instead of XGBoost only) change the Cox price_diff HR?
#
# Ensemble: simple average of log-price predictions from:
#   - XGBoost (boost_tree, same tuned spec as the main pipeline)
#   - Random Survival Forest via ranger (300 trees, default hyperparameters,
#     fitted on the same pre-processed training data as XGBoost)
#
# Survival model: right-censored Cox (same as C2 baseline) with LASSO term
# selection and unregularized coxph() refit.
#
# SOLD population: ensemble fair prices from the two models above.
# CENSORED population: KNN fair prices from censored_pop_knn_df.rds (saved by
#   script 16). This reuses the C2 censored-population construction and means
#   the test isolates the ML-model-choice effect for the sold population.
#
# Outputs: robustness_data/17_ensemble_rightcensored.csv

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

message("Loading data ", Sys.time())
load("data/setup.RData")           # training_df, rec_prep, boost_wf, df
load("data/boost_tree_tune.RData") # boost_tree_tune, boost_tree_spec
load("data/surv_raw_df.RData")     # surv_raw_df (sold population, KNN fair prices)
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")
message("Data loaded ", Sys.time())

LOG_PRICE_MEAN <- mean(log(training_df$price))
LOG_PRICE_SD   <- sd(log(training_df$price))

# ---------------------------------------------------------------------------
# 1. Fit single-split XGBoost on training data (same as 07_imputation)
# ---------------------------------------------------------------------------
message("Fitting single-split XGBoost ", Sys.time())
wf_xgb <- boost_wf %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))
model_xgb <- parsnip::fit(wf_xgb, juice(rec_prep))
message("XGBoost done ", Sys.time())

# ---------------------------------------------------------------------------
# 2. Fit ranger RF on the same preprocessed training data
# ---------------------------------------------------------------------------
message("Fitting ranger RF (300 trees) on preprocessed training data ", Sys.time())
baked_training <- juice(rec_prep)   # step_normalize + step_corr + step_zv applied
set.seed(123)
rf_model <- ranger::ranger(
  price ~ .,
  data          = baked_training,
  num.trees     = 300,
  min.node.size = 5,
  verbose       = FALSE
)
message("Ranger RF done ", Sys.time())
rm(baked_training); invisible(gc())

# ---------------------------------------------------------------------------
# 3. Compute ensemble fair prices for the SOLD population (df)
# ---------------------------------------------------------------------------
message("Predicting ensemble fair prices for sold population ", Sys.time())
baked_df     <- bake(rec_prep, df)

pred_xgb_df  <- predict(model_xgb, new_data = baked_df)$.pred
pred_rf_df   <- predict(rf_model,  data = baked_df)$predictions
pred_ens_df  <- (pred_xgb_df + pred_rf_df) / 2   # average on normalized log-price scale

fair_price_ens_df <- df %>%
  select(id) %>%
  mutate(
    fair_price_ens = exp(pred_ens_df * LOG_PRICE_SD + LOG_PRICE_MEAN)
  )

cat("Ensemble fair_price summary (sold):\n")
print(summary(fair_price_ens_df$fair_price_ens))
rm(baked_df, pred_xgb_df, pred_rf_df, pred_ens_df); invisible(gc())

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
rm(fair_price_ens_df, model_xgb, rf_model); invisible(gc())

rc_ens_df <- bind_rows(
  surv_ens_sold_df %>% mutate(across(where(is.factor), as.character)),
  censored_pop_df  %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()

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
  scenario    = "Ensemble (XGBoost + ranger RF, right-censored)",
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
    "Ensemble: simple average of normalized-log-price predictions from",
    "  (a) XGBoost (tuned boost_tree spec, single-split pre-Jul-2021 training)",
    "  (b) ranger random forest (300 trees, min.node.size=5, seed=123,",
    "       same preprocessed training data as XGBoost -- step_normalize +",
    "       step_corr + step_zv applied via rec_prep from setup.RData).",
    "Averaging is performed on the normalized log-price scale; back-transformed",
    "  via exp(pred * LOG_PRICE_SD + LOG_PRICE_MEAN).",
    "Sold population: ensemble fair prices joined to surv_raw_df by id.",
    "Censored population: KNN fair prices from censored_pop_knn_df.rds",
    "  (identical to C2 / 01_02_censoring_and_delisting.R).",
    "Cox: LASSO term selection (cv.glmnet, C-index, 1-SE rule, n_cv=10k,",
    "  seed=123), then unregularized coxph() refit; numeric covariates",
    "  standardized; concordance = Harrell's C from coxph().",
    "Interpretation: if HR for ensemble ≈ HR for XGBoost-only (C2),",
    "  the price-deviation signal is robust to the choice of ML predictor."
  ),
  "robustness_data/17_ensemble_rightcensored_note.txt"
)

message("Saved robustness_data/17_ensemble_rightcensored.csv")
message("Done ", Sys.time())
