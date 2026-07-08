library(tidyverse)
library(survival)
library(glmnet)
library(ranger)

# R1/R2: Cox and RSF fitted only on the 90–110% price_diff window.
# Motivated by the U-shaped partial-dependence finding in fig7_median_comparison:
# the RSF predicts fastest sales at ~95–102% of fair value; extreme underpricing
# (≤75%) and overpricing (≥115%) may have different dynamics. Restricting the
# training and evaluation set to the near-fair-value corridor tests whether the
# price effect is stable where data density is highest (87% of observations).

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

range_df <- baseline_df %>% filter(price_diff >= 0.9, price_diff <= 1.1)
message("range_df (90–110%) n=", nrow(range_df), "  events=", sum(range_df$sold))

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
message("R1: selecting LASSO terms on 90–110% range ", Sys.time())
terms_r <- select_cox_terms(range_df)
message("  n_terms=", length(terms_r))

num_r <- range_df %>% dplyr::select(all_of(terms_r)) %>% dplyr::select(where(is.numeric)) %>% names()
design_r <- range_df %>%
  dplyr::select(all_of(terms_r), duration, sold) %>%
  mutate(across(all_of(num_r), ~ as.numeric(scale(.))))

message("R1: fitting Cox (full range subset) ", Sys.time())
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
  scenario       = "Cox price_diff 90-110%",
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

# ── R2: RSF (100k subsample, 100 trees — consistent with S3 in script 15) ────
RSF_N <- 1e5L
message("R2: fitting RSF on 90–110% range (subsample n=", RSF_N, ") ", Sys.time())
set.seed(123)
rsf_design_r <- range_df %>%
  dplyr::select(all_of(terms_r), duration, sold) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  sample_n(RSF_N)

rsf_r <- ranger(
  Surv(duration, sold) ~ .,
  data         = rsf_design_r,
  num.trees    = 100L,
  num.threads  = parallel::detectCores(),
  importance   = "none",
  splitrule    = "logrank",
  write.forest = FALSE,
  verbose      = FALSE
)
message("  OOB concordance=", round(1 - rsf_r$prediction.error, 4))

result_r2 <- tibble(
  scenario       = "RSF price_diff 90-110%",
  model          = "RSF",
  price_var      = "price_diff",
  n              = nrow(rsf_design_r),
  n_events       = sum(rsf_design_r$sold),
  n_terms        = length(terms_r),
  concordance    = round(1 - rsf_r$prediction.error, 4),
  concordance_cv = round(1 - rsf_r$prediction.error, 4),
  hr_per_1sd     = NA_real_,
  ph_pval        = NA_real_,
  ph_global      = NA_real_
)
message("R2 done")

result_df <- bind_rows(result_r1, result_r2)
print(result_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(result_df, "robustness_data/19_price_range_90_110.csv")
message("Saved robustness_data/19_price_range_90_110.csv")
message("Done ", Sys.time())
