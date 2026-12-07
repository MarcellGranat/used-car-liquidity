library(tidyverse)
library(tidymodels)
library(survival)
library(glmnet)

# 21_rolling_window_oos_price.R
# ==============================
# Reviewer #2, point 1: codes/predict_price.R's rolling-window XGBoost price
# model fits EACH window's model and then scores THAT SAME window with it
# (predict(model, new_data = .x) where .x is also the training data) --
# in-sample fitted values, not genuinely out-of-sample/prospective scoring
# (confirmed by inspecting codes/predict_price.R lines 43-61).
#
# This script rebuilds the price-to-value ratio (price_diff) for the SOLD
# population using a genuinely out-of-sample scoring scheme. An earlier
# version of this script used an expanding window (window m scored by a
# model trained on ALL of windows 1..(m-1)), but that confounds genuine
# out-of-sample uncertainty with inflation: later windows get scored by a
# model whose training data is increasingly dominated by older, cheaper
# listings, so the model systematically underpredicts later prices for
# reasons that have nothing to do with estimation error.
#
# Instead, each window m is scored via 2-fold cross-fitting WITHIN that
# window: window m's listings are randomly split in half, one XGBoost model
# is trained on each half and scores the other half. This keeps every
# prediction genuinely out-of-sample (no listing is ever scored by a model
# trained on it) while keeping the training data contemporaneous with the
# scored data, so the comparison isolates look-ahead bias without
# introducing a new inflation-driven bias. Uses the exact same finalized
# recipe/hyperparameters as the published model (data/boost_tree_tune.RData,
# data/setup.RData).
#
# Scope: SOLD population only. The censored/active population's fair price
# (robustness_data/censored_pop_knn_df.rds) comes from a separate mechanism
# (the LAST sold-window model applied to unseen unsold listings) that is NOT
# subject to this specific in-sample leakage, so it is reused UNCHANGED.
#
# This script does NOT touch data/fair_prices_df.RData, data/surv_raw_df.RData,
# or any existing robustness output -- it only reads them and writes new
# files under robustness_data/21_*.

message("Loading data ", Sys.time())
load("data/boost_tree_tune.RData")   # boost_tree_tune, boost_tree_spec
load("data/setup.RData")             # training_df, rec_prep, boost_wf
load("data/cars_data_imputed.RData") # cars_data_imputed, accessories_df, prices_df, last_price_df
load("data/mca.RData")               # mca_factor_df
load("data/surv_raw_df.RData")       # surv_raw_df (published, in-sample fair_price/price_diff)
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")
message("Data loaded ", Sys.time())

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")
LOG_PRICE_MEAN <- mean(log(training_df$price))
LOG_PRICE_SD   <- sd(log(training_df$price))

wf <- boost_wf %>%
  add_model(boost_tree_spec) %>%
  finalize_workflow(select_best(boost_tree_tune))

# --- Rebuild the exact sold-population `df` from codes/predict_price.R -----
combined_df <- last_price_df %>%
  select(id, date = end, price) %>%
  arrange(desc(date)) %>%
  filter(!duplicated(id)) %>%
  left_join(
    select(cars_data_imputed, id, where(~ is.numeric(.) | n_distinct(.) < 10)),
    by = "id"
  ) %>%
  filter(!is.na(kilometerora_allasa) & !is.na(price)) %>%
  left_join(mca_factor_df, by = "id")

price_change_df <- prices_df %>%
  group_by(id) %>%
  summarise(
    min_price = min(price, na.rm = TRUE), max_price = max(price, na.rm = TRUE),
    price_change = max_price / min_price, .groups = "drop"
  )

df <- combined_df %>%
  anti_join(filter(price_change_df, price_change > 5) %>% select(id), by = "id") %>%
  filter(price <= 3e7 & price >= 3e5 & !is.na(fct_1)) %>%
  na.omit() %>%
  filter(allapot != "Other")

message("df n=", nrow(df))

# --- Within-window 2-fold cross-fit out-of-sample scoring -------------------
chunked_df <- df %>%
  arrange(date) %>%
  mutate(m = row_number() %/% 9000 + 1) %>%
  group_by(m) %>%
  # name-based nesting, same fix as codes/predict_price.R
  nest(id = c(id, date), data = -c(id, date, m)) %>%
  ungroup() %>%
  arrange(m)

n_windows <- max(chunked_df$m)
message("n_windows=", n_windows)

baked_list <- map2(chunked_df$id, chunked_df$data, ~ bake(object = rec_prep, bind_cols(.x, .y)))

set.seed(123)
oos_pred_list <- vector("list", n_windows)
for (i in seq_len(n_windows)) {
  nw <- nrow(baked_list[[i]])
  message("Window ", i, "/", n_windows, " (n=", nw, ") ", Sys.time())
  fold  <- sample(rep(1:2, length.out = nw))
  preds <- numeric(nw)
  for (f in 1:2) {
    train_data <- baked_list[[i]][fold != f, ]
    score_data <- baked_list[[i]][fold == f, ]
    model <- parsnip::fit(object = wf, train_data)
    preds[fold == f] <- predict(model, new_data = score_data)$.pred
  }
  oos_pred_list[[i]] <- tibble(.pred = preds)
}

fair_price_oos_df <- chunked_df %>%
  mutate(fit = oos_pred_list) %>%
  select(id, fit) %>%
  unnest(c(id, fit)) %>%
  transmute(id, fair_price_oos = exp(.pred * LOG_PRICE_SD + LOG_PRICE_MEAN))

message("fair_price_oos_df n=", nrow(fair_price_oos_df))
dir.create("robustness_data", showWarnings = FALSE)
saveRDS(fair_price_oos_df, "robustness_data/21_fair_price_oos_df.rds")

# --- Swap into surv_raw_df (same pattern as the existing "alt fair price"
# checks in robustness/16_imputation_rightcensored.R, e.g. surv_alt_sold_df) -
surv_oos_sold_df <- surv_raw_df %>%
  select(-fair_price, -price_diff) %>%
  inner_join(fair_price_oos_df, by = "id") %>%
  mutate(fair_price = fair_price_oos, price_diff = offer_price / fair_price, sold = TRUE) %>%
  select(-fair_price_oos)

message("surv_oos_sold_df n=", nrow(surv_oos_sold_df), " (published surv_raw_df n=", nrow(surv_raw_df), ")")

# --- Table 4-style comparison: in-sample vs OOS price_diff distribution ----
quarter_summary <- function(.data, price_var, label) {
  .data %>%
    mutate(
      qb = lubridate::floor_date(date_end, "quarter"),
      qe = lubridate::ceiling_date(date_end, "quarter")
    ) %>%
    drop_na(all_of(price_var)) %>%
    group_by(qb, qe) %>%
    summarise(
      source = label,
      n      = n(),
      min    = min(.data[[price_var]]) - 1,
      q25    = quantile(.data[[price_var]], .25) - 1,
      median = quantile(.data[[price_var]], .5) - 1,
      q75    = quantile(.data[[price_var]], .75) - 1,
      max    = max(.data[[price_var]]) - 1,
      sd     = sd(.data[[price_var]]),
      .groups = "drop"
    )
}

table4_in_sample <- quarter_summary(surv_raw_df,     "price_diff", "in-sample (published)")
table4_oos       <- quarter_summary(surv_oos_sold_df, "price_diff", "out-of-sample (this script)")

table4_comparison <- bind_rows(table4_in_sample, table4_oos) %>% arrange(qb, source)
print(table4_comparison)
write_csv(table4_comparison, "robustness_data/21_table4_comparison.csv")

# --- Cox: right-censored baseline with OOS price_diff vs published --------
build_right_censored <- function(sold_df) {
  bind_rows(
    sold_df %>% mutate(across(where(is.factor), as.character)),
    censored_pop_df %>% mutate(across(where(is.factor), as.character))
  ) %>%
    mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
    mutate(across(where(is.factor), droplevels)) %>%
    drop_na()
}

select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv <- cv_df %>% transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

oos_concordance_cox <- function(.data, terms, k = 5L, seed = 123L) {
  set.seed(seed)
  d     <- .data %>% filter(duration > 0)
  n     <- nrow(d)
  folds <- sample(rep(seq_len(k), length.out = n))
  num_t <- d %>% select(all_of(terms)) %>% select(where(is.numeric)) %>% names()
  oof_lp <- numeric(n)
  for (fold in seq_len(k)) {
    tr <- d[folds != fold, ]
    te <- d[folds == fold, ]
    ctrs <- setNames(sapply(num_t, function(v) mean(tr[[v]], na.rm = TRUE)), num_t)
    sds  <- setNames(sapply(num_t, function(v) sd(tr[[v]],   na.rm = TRUE)), num_t)
    tr_d <- tr %>% select(all_of(terms), duration, sold)
    te_d <- te %>% select(all_of(terms), duration, sold)
    for (v in num_t) { tr_d[[v]] <- (tr_d[[v]] - ctrs[[v]]) / sds[[v]]; te_d[[v]] <- (te_d[[v]] - ctrs[[v]]) / sds[[v]] }
    oof_lp[folds == fold] <- predict(coxph(Surv(duration, sold) ~ ., data = tr_d), newdata = te_d, type = "lp")
  }
  conc <- concordance(Surv(d$duration, d$sold) ~ oof_lp)$concordance
  max(conc, 1 - conc)
}

fit_price_diff_hr <- function(.data, terms, label) {
  message("  Fitting Cox: ", label)
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  design_df <- .data %>% filter(duration > 0) %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    mutate(across(where(is.numeric) & !any_of(c("duration", "sold")), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  message("  OOS concordance: ", label, " ", Sys.time())
  conc_oos  <- oos_concordance_cox(.data, terms)
  ph        <- tryCatch(cox.zph(fit), error = function(e) NULL)
  ph_price  <- if (!is.null(ph) && "price_diff" %in% rownames(ph$table)) ph$table["price_diff", "p"] else NA_real_
  ph_global <- if (!is.null(ph)) ph$table["GLOBAL",     "p"] else NA_real_
  broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term == "price_diff") %>%
    transmute(
      label, n = fit$n, n_events = fit$nevent,
      hr_per_1sd = estimate, se = std.error, conf.low, conf.high, p.value,
      concordance = conc_oos, ph_pval = ph_price, ph_global = ph_global
    )
}

message("Building right-censored baselines ", Sys.time())
rc_in_sample_df <- build_right_censored(mutate(surv_raw_df, sold = TRUE))
rc_oos_df       <- build_right_censored(surv_oos_sold_df)
message("  rc_in_sample_df n=", nrow(rc_in_sample_df), "  rc_oos_df n=", nrow(rc_oos_df))

# Terms selected ONCE on the published in-sample baseline and reused for both
# fits, so the comparison isolates the effect of the price-scoring change
# alone (same covariate set, same censored population, only price_diff differs).
message("Selecting LASSO terms (shared across both fits) ", Sys.time())
cox_terms <- select_cox_terms(rc_in_sample_df)
if (!"price_diff" %in% cox_terms) cox_terms <- c(cox_terms, "price_diff")
cat("Selected", length(cox_terms), "terms\n")

result_in_sample <- fit_price_diff_hr(rc_in_sample_df, cox_terms, "in-sample (published baseline, recomputed here)")
result_oos       <- fit_price_diff_hr(rc_oos_df,       cox_terms, "out-of-sample (within-window cross-fit)")

hr_comparison <- bind_rows(result_in_sample, result_oos)
print(hr_comparison)
write_csv(hr_comparison, "robustness_data/21_hr_comparison.csv")

message("Done ", Sys.time())
