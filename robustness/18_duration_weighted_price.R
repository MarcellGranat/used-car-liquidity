library(tidyverse)
library(tidymodels)
library(survival)
library(glmnet)

# Duration-weighted average price robustness check (P5)
# =======================================================
# Offer price = weighted average of all daily listing prices, weighted by the
# number of days the vehicle was listed at each price level.
# Decimal errors (any price in history × or ÷ ~1000) are excluded.
# Both ML target and Cox offer_price use this definition (consistent).
# Survival baseline: right-censored (C2).
#
# Pipeline:
#   1. Compute duration-weighted avg from raw price panel (all cars).
#   2. Exclude cars with max_price / min_price > 500 (×1000 decimal typos).
#   3. Swap price column in df (setup.RData) → build rec_prep on training split.
#   4. Single-split XGBoost: train on pre-2021-07-01, predict all sold + unsold.
#   5. Right-censored Cox (LASSO term selection, unregularized coxph refit).

FINAL_OBSERVATION_DATE <- readRDS("robustness_data/00_final_observation_date.rds")
NON_PREDICTOR_COLS     <- c("id", "date_start", "date_end", "duration", "sold")

message("Loading data ", Sys.time())
load("data/setup.RData")            # df, boost_wf
load("data/boost_tree_tune.RData")  # boost_tree_tune, boost_tree_spec
load("data/surv_raw_df.RData")      # surv_raw_df
load("data/unsold_cars.RData")      # last_prices_unsold_df, cars_unsold_df
load("data/mca_unsold_df")          # mca_unsold_df
message("Data loaded ", Sys.time())

# ---------------------------------------------------------------------------
# 1. Duration-weighted average prices (sold + unsold from raw panel)
# ---------------------------------------------------------------------------
message("Computing duration-weighted prices ", Sys.time())
raw_panel <- readRDS("robustness_data/00_raw_price_panel.rds")

dwt_df <- raw_panel %>%
  arrange(id, date) %>%
  group_by(id) %>%
  mutate(days = as.integer(coalesce(as.integer(lead(date) - date), 1L))) %>%
  summarise(
    avg_wtd  = sum(price * days) / sum(days),
    min_p    = min(price),
    max_p    = max(price),
    .groups  = "drop"
  ) %>%
  filter(max_p / min_p <= 500)    # exclude ×1000 decimal typos

cat("Cars after decimal-error filter:", nrow(dwt_df),
    "| removed:", nrow(raw_panel %>% distinct(id)) - nrow(dwt_df), "\n")
rm(raw_panel); invisible(gc())

# ---------------------------------------------------------------------------
# 2. ML sold dataset: swap price column in df (keeps all other features)
# ---------------------------------------------------------------------------
df_dwt <- df %>%
  select(-price) %>%
  inner_join(dwt_df %>% select(id, price = avg_wtd), by = "id") %>%
  filter(price >= 3e5, price <= 3e7) %>%
  drop_na(price)

training_dwt <- df_dwt %>% filter(date < "2021-07-01")
test_dwt     <- df_dwt %>% filter(date >= "2021-07-01")

cat("ML sold dataset: n=", nrow(df_dwt),
    " | train:", nrow(training_dwt), " test:", nrow(test_dwt), "\n")

LOG_PRICE_MEAN_DWT <- mean(log(training_dwt$price))
LOG_PRICE_SD_DWT   <- sd(log(training_dwt$price))

# ---------------------------------------------------------------------------
# 3. Recipe and workflow
# ---------------------------------------------------------------------------
rec_prep_dwt <- recipe(price ~ ., data = training_dwt) %>%
  step_log(all_outcomes()) %>%
  step_rm(id, date) %>%
  step_normalize(all_numeric()) %>%
  step_corr(all_numeric()) %>%
  step_zv(all_numeric()) %>%
  prep(retain = TRUE)

boost_rec_dwt <- recipe(price ~ ., data = juice(rec_prep_dwt)) %>%
  step_dummy(all_nominal(), one_hot = TRUE)

wf_dwt <- workflow() %>%
  add_recipe(boost_rec_dwt) %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune, metric = "rmse"))

# ---------------------------------------------------------------------------
# 4. Fit XGBoost on training data
# ---------------------------------------------------------------------------
message("Fitting XGBoost (duration-weighted price) ", Sys.time())
model_dwt <- parsnip::fit(wf_dwt, juice(rec_prep_dwt))
message("Done ", Sys.time())

# OOS R² on held-out test set (post-2021-07-01)
baked_test <- bake(rec_prep_dwt, test_dwt)
pred_test  <- predict(model_dwt, new_data = baked_test)$.pred
ml_rsq     <- 1 - sum((baked_test$price - pred_test)^2) /
                  sum((baked_test$price - mean(baked_test$price))^2)
ml_n       <- nrow(df_dwt)
cat("ML OOS R² (normalized log-price):", round(ml_rsq, 4),
    " | ML n:", ml_n, "\n")

# ---------------------------------------------------------------------------
# 5. Fair prices for all sold cars
# ---------------------------------------------------------------------------
message("Predicting fair prices for sold population ", Sys.time())
baked_all <- bake(rec_prep_dwt, df_dwt)
pred_all  <- predict(model_dwt, new_data = baked_all)$.pred
fp_sold_df <- df_dwt %>%
  select(id) %>%
  mutate(fair_price = exp(pred_all * LOG_PRICE_SD_DWT + LOG_PRICE_MEAN_DWT))
rm(baked_all, pred_all); invisible(gc())

# ---------------------------------------------------------------------------
# 6. Fair prices for unsold / censored cars (same model)
# ---------------------------------------------------------------------------
message("Building unsold ML dataset ", Sys.time())
df_unsold_dwt <- last_prices_unsold_df %>%
  select(id, date = end) %>%
  arrange(desc(date)) %>%
  filter(!duplicated(id)) %>%
  inner_join(dwt_df %>% select(id, price = avg_wtd), by = "id") %>%
  left_join(select(cars_unsold_df, id, where(~ is.numeric(.) | n_distinct(.) < 10L))) %>%
  filter(!is.na(kilometerora_allasa), !is.na(price)) %>%
  left_join(mca_unsold_df) %>%
  filter(price >= 3e5, price <= 3e7, !is.na(fct_1)) %>%
  na.omit() %>%
  filter(allapot != "Other")

cat("Unsold ML dataset: n=", nrow(df_unsold_dwt), "\n")

baked_unsold <- bake(rec_prep_dwt, df_unsold_dwt)
pred_unsold  <- predict(model_dwt, new_data = baked_unsold)$.pred
fp_unsold_df <- df_unsold_dwt %>%
  select(id) %>%
  mutate(fair_price = exp(pred_unsold * LOG_PRICE_SD_DWT + LOG_PRICE_MEAN_DWT))
rm(baked_unsold, pred_unsold, df_unsold_dwt, model_dwt); invisible(gc())

# ---------------------------------------------------------------------------
# 7. Build sold survival df with duration-weighted offer_price
# ---------------------------------------------------------------------------
sold_surv_df <- surv_raw_df %>%
  select(-offer_price, -fair_price, -price_diff) %>%
  inner_join(dwt_df %>% select(id, offer_price = avg_wtd), by = "id") %>%
  inner_join(fp_sold_df, by = "id") %>%
  mutate(price_diff = offer_price / fair_price, sold = TRUE) %>%
  select(-fair_price)
cat("Sold survival rows:", nrow(sold_surv_df), "\n")
rm(fp_sold_df, surv_raw_df); invisible(gc())

# ---------------------------------------------------------------------------
# 8. Build censored survival df with duration-weighted offer_price
# ---------------------------------------------------------------------------
censored_base <- readRDS("robustness_data/censored_pop_knn_df.rds")

censored_surv_df <- censored_base %>%
  select(-offer_price, -any_of("fair_price"), -price_diff) %>%
  inner_join(dwt_df %>% select(id, offer_price = avg_wtd), by = "id") %>%
  inner_join(fp_unsold_df, by = "id") %>%
  mutate(price_diff = offer_price / fair_price) %>%
  select(-fair_price)
cat("Censored survival rows:", nrow(censored_surv_df), "\n")
rm(censored_base, fp_unsold_df, dwt_df); invisible(gc())

# ---------------------------------------------------------------------------
# 9. Combine into right-censored df
# ---------------------------------------------------------------------------
rc_df <- bind_rows(
  sold_surv_df    %>% mutate(across(where(is.factor), as.character)),
  censored_surv_df %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na() %>%
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  filter(duration > 0)
cat("Right-censored df: n=", nrow(rc_df), " sold=", sum(rc_df$sold), "\n")
rm(censored_surv_df); invisible(gc())  # sold_surv_df kept for section 12

# ---------------------------------------------------------------------------
# 10. LASSO term selection
# ---------------------------------------------------------------------------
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

select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv  <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv  <- cv_df %>% transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x     <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y     <- .data %>% filter(duration > 0) %>%
    transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

message("LASSO term selection ", Sys.time())
cox_terms <- select_cox_terms(rc_df)
cat("Selected", length(cox_terms), "terms\n")

# ---------------------------------------------------------------------------
# 11. Unregularized Cox refit
# ---------------------------------------------------------------------------
message("Fitting Cox ", Sys.time())
numeric_terms <- rc_df %>% select(all_of(cox_terms)) %>% select(where(is.numeric)) %>% names()
design_df <- rc_df %>%
  select(all_of(cox_terms), duration, sold) %>%
  mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))

fit    <- coxph(Surv(duration, sold) ~ ., data = design_df)
message("OOS concordance (right-censored) ", Sys.time())
conc_oos_rc <- oos_concordance_cox(rc_df, cox_terms)
ph_rc        <- tryCatch(cox.zph(fit), error = function(e) NULL)
ph_price_rc  <- if (!is.null(ph_rc)) ph_rc$table["price_diff", "p"] else NA_real_
ph_global_rc <- if (!is.null(ph_rc)) ph_rc$table["GLOBAL",     "p"] else NA_real_
message("OOS concordance done ", Sys.time())
hr_row <- broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
  filter(term == "price_diff")

result_df <- tibble(
  scenario    = "duration-weighted avg price (right-censored)",
  ml_n        = ml_n,
  ml_rsq      = round(ml_rsq, 4),
  n           = fit$n,
  n_events    = fit$nevent,
  hr_per_1sd  = hr_row$estimate,
  se          = hr_row$std.error,
  conf_low    = hr_row$conf.low,
  conf_high   = hr_row$conf.high,
  p_value     = hr_row$p.value,
  concordance = conc_oos_rc,
  ph_pval     = ph_price_rc,
  ph_global   = ph_global_rc
)

print(result_df)

# ---------------------------------------------------------------------------
# 12. Sold-only Cox (no censored population)
# ---------------------------------------------------------------------------
sold_only_df <- sold_surv_df %>%
  mutate(across(where(is.factor), as.character)) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na() %>%
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  filter(duration > 0)
cat("Sold-only df: n=", nrow(sold_only_df), "\n")

message("LASSO term selection (sold-only) ", Sys.time())
cox_terms_sold <- select_cox_terms(sold_only_df)
cat("Selected", length(cox_terms_sold), "terms\n")

message("Fitting Cox (sold-only) ", Sys.time())
numeric_terms_sold <- sold_only_df %>% select(all_of(cox_terms_sold)) %>% select(where(is.numeric)) %>% names()
design_sold_df <- sold_only_df %>%
  select(all_of(cox_terms_sold), duration, sold) %>%
  mutate(across(all_of(numeric_terms_sold), ~ as.numeric(scale(.))))

fit_sold    <- coxph(Surv(duration, sold) ~ ., data = design_sold_df)
message("OOS concordance (sold-only) ", Sys.time())
conc_oos_sold  <- oos_concordance_cox(sold_only_df, cox_terms_sold)
ph_sold        <- tryCatch(cox.zph(fit_sold), error = function(e) NULL)
ph_price_sold  <- if (!is.null(ph_sold)) ph_sold$table["price_diff", "p"] else NA_real_
ph_global_sold <- if (!is.null(ph_sold)) ph_sold$table["GLOBAL",     "p"] else NA_real_
message("OOS concordance done ", Sys.time())
hr_row_sold <- broom::tidy(fit_sold, conf.int = TRUE, exponentiate = TRUE) %>%
  filter(term == "price_diff")

result_sold_df <- tibble(
  scenario    = "duration-weighted avg price (sold only)",
  ml_n        = ml_n,
  ml_rsq      = round(ml_rsq, 4),
  n           = fit_sold$n,
  n_events    = fit_sold$nevent,
  hr_per_1sd  = hr_row_sold$estimate,
  se          = hr_row_sold$std.error,
  conf_low    = hr_row_sold$conf.low,
  conf_high   = hr_row_sold$conf.high,
  p_value     = hr_row_sold$p.value,
  concordance = conc_oos_sold,
  ph_pval     = ph_price_sold,
  ph_global   = ph_global_sold
)
print(result_sold_df)

# ---------------------------------------------------------------------------
# 13. Save both rows
# ---------------------------------------------------------------------------
dir.create("robustness_data", showWarnings = FALSE)
write_csv(bind_rows(result_df, result_sold_df), "robustness_data/18_duration_weighted_price.csv")
message("Saved robustness_data/18_duration_weighted_price.csv")
message("Done ", Sys.time())
