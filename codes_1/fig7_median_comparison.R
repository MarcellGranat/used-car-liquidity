library(tidyverse)
library(survival)
library(glmnet)
library(ranger)

# Extend Figure 7: overlay the 50% (median) selling-time contour for the top
# models ranked by OOS concordance. Background filled contour from Cox baseline.
#
# Models (all on C2 right-censored baseline, price_diff x-axis):
#   (1) Cox + price_diff   C=0.593  [published baseline]
#   (2) RSF + offer_price  C=0.613  [2nd-best overall]
#   (3) RSF + price_diff   C=0.626  [best overall]
# For RSF+offer_price the x-axis is reconstructed via:
#   offer_price = price_diff × median(fair_price)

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

# LASSO term selection
select_cox_terms <- function(.data, exclude_vars = character(0), seed = 123L, n_cv = 1e4) {
  set.seed(seed)
  feat_cols <- setdiff(names(.data), c(NON_PREDICTOR_COLS, exclude_vars))
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv  <- cv_df %>% dplyr::select(all_of(feat_cols)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv  <- cv_df %>% transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x     <- .data %>% filter(duration > 0) %>% dplyr::select(all_of(feat_cols))
  y     <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se) %>% broom::tidy() %>% pull(term)
}

# ── Term selection ─────────────────────────────────────────────────────────────
message("Selecting terms: price_diff model ", Sys.time())
terms_pd <- select_cox_terms(baseline_df)                         # price_diff terms
message("  n=", length(terms_pd))

message("Selecting terms: offer_price model ", Sys.time())
terms_op <- select_cox_terms(baseline_df, exclude_vars = "price_diff")
if (!"offer_price" %in% terms_op) terms_op <- c(terms_op, "offer_price")
message("  n=", length(terms_op))

# ── Cox baseline (price_diff) — used for the background contour ────────────────
num_pd   <- baseline_df %>% dplyr::select(all_of(terms_pd)) %>% dplyr::select(where(is.numeric)) %>% names()
design_pd <- baseline_df %>%
  dplyr::select(all_of(terms_pd), duration, sold) %>%
  mutate(across(all_of(num_pd), ~ as.numeric(scale(.))))
message("Fitting Cox (price_diff) ", Sys.time())
cox_pd <- coxph(Surv(duration, sold) ~ ., data = design_pd)
message("  concordance=", round(cox_pd$concordance["concordance"], 4))

# ── Shared covariate baseline (median/mode) ───────────────────────────────────
PRICE_GRID <- seq(0.50, 3.00, length.out = 101)
N_PRICE    <- length(PRICE_GRID)
T_MAX      <- 300L
T_GRID     <- 0L:T_MAX

fac_all <- baseline_df %>% dplyr::select(any_of(union(terms_pd, terms_op))) %>%
  dplyr::select(where(is.factor)) %>% names()
log_all <- baseline_df %>% dplyr::select(any_of(union(terms_pd, terms_op))) %>%
  dplyr::select(where(is.logical)) %>% names()

fac_modes <- setNames(lapply(fac_all, function(v) {
  tbl <- sort(table(baseline_df[[v]], useNA = "no"), decreasing = TRUE)
  factor(names(tbl)[1], levels = levels(baseline_df[[v]]))
}), fac_all)

log_modes <- setNames(lapply(log_all, function(v) {
  as.logical(names(which.max(table(baseline_df[[v]], useNA = "no"))))
}), log_all)

median_fair_price <- median(baseline_df$fair_price, na.rm = TRUE)
message("Median fair price: ", round(median_fair_price))

# Helper: build raw (unstandardised) newdata for a given term set + price column
build_nd <- function(terms, price_col, price_vals) {
  num_v <- baseline_df %>% dplyr::select(all_of(terms)) %>%
    dplyr::select(where(is.numeric)) %>% names()
  fac_v <- baseline_df %>% dplyr::select(all_of(terms)) %>%
    dplyr::select(where(is.factor)) %>% names()
  log_v <- baseline_df %>% dplyr::select(all_of(terms)) %>%
    dplyr::select(where(is.logical)) %>% names()

  nd <- tibble(!!price_col := price_vals)
  for (v in setdiff(num_v, price_col))
    nd[[v]] <- median(baseline_df[[v]], na.rm = TRUE)
  for (v in fac_v) nd[[v]] <- rep(fac_modes[[v]], N_PRICE)
  for (v in log_v) nd[[v]] <- rep(log_modes[[v]], N_PRICE)
  nd %>% dplyr::select(all_of(terms))
}

# Standardise numeric columns using full-baseline stats
standardise_nd <- function(nd, terms) {
  num_v <- baseline_df %>% dplyr::select(all_of(terms)) %>%
    dplyr::select(where(is.numeric)) %>% names()
  for (v in num_v) {
    mn <- mean(baseline_df[[v]], na.rm = TRUE)
    sd <- sd(baseline_df[[v]],   na.rm = TRUE)
    nd[[v]] <- (nd[[v]] - mn) / sd
  }
  nd
}

# ── Cox survfit → background contour ──────────────────────────────────────────
nd_cox <- build_nd(terms_pd, "price_diff", PRICE_GRID) %>% standardise_nd(terms_pd)
message("survfit Cox ", Sys.time())
sf_cox    <- survfit(cox_pd, newdata = nd_cox)
surv_mat  <- vapply(seq_len(N_PRICE), function(j) {
  stepfun(sf_cox$time, c(1, sf_cox$surv[, j]))(T_GRID)
}, numeric(length(T_GRID)))

# ── RSF fits (100k subsample, write.forest=TRUE for predict) ──────────────────
RSF_N <- min(1e5L, nrow(baseline_df))

fit_rsf <- function(terms, label) {
  set.seed(123)
  samp <- baseline_df %>%
    dplyr::select(all_of(terms), duration, sold) %>%
    sample_n(RSF_N) %>%
    mutate(across(where(is.factor), droplevels))
  message("Fitting RSF ", label, " (n=", RSF_N, ") ", Sys.time())
  rsf <- ranger(
    Surv(duration, sold) ~ .,
    data         = samp,
    num.trees    = 100L,
    num.threads  = parallel::detectCores(),
    importance   = "none",
    splitrule    = "logrank",
    write.forest = TRUE,
    verbose      = FALSE
  )
  message("  OOB concordance: ", round(1 - rsf$prediction.error, 4))
  rsf
}

rsf_pd <- fit_rsf(terms_pd, "price_diff")
rsf_op <- fit_rsf(terms_op, "offer_price")

# ── RSF median predictions ────────────────────────────────────────────────────
# Partial-dependence median for RSF.
# ref_full must include fair_price and offer_price (for covariate consistency).
# model_terms: only those columns are passed to predict().
rsf_median_pd <- function(rsf_fit, ref_full, price_col, price_vals, model_terms,
                           raw_out_name = NULL) {
  ref <- ref_full %>% mutate(across(where(is.factor), droplevels))
  raw_med <- vapply(seq_along(price_vals), function(i) {
    pd <- ref
    pd[[price_col]] <- price_vals[i]
    if (price_col == "price_diff" && "offer_price" %in% names(pd) && "fair_price" %in% names(ref)) {
      pd[["offer_price"]] <- price_vals[i] * ref[["fair_price"]]
    }
    if (price_col == "offer_price" && "price_diff" %in% names(pd) && "fair_price" %in% names(ref)) {
      pd[["price_diff"]] <- price_vals[i] / ref[["fair_price"]]
    }
    pred     <- predict(rsf_fit, data = pd %>% dplyr::select(all_of(model_terms)))
    avg_surv <- colMeans(pred$survival)
    times    <- pred$unique.death.times
    svec     <- c(1, avg_surv); tvec <- c(0, times)
    if (all(svec > 0.5)) return(NA_real_)
    idx <- max(which(svec > 0.5))
    t1 <- tvec[idx]; s1 <- svec[idx]
    t2 <- tvec[idx + 1L]; s2 <- svec[idx + 1L]
    t1 + (t2 - t1) * (0.5 - s1) / (s2 - s1)
  }, numeric(1))
  # Optionally export raw medians for diagnostics
  if (!is.null(raw_out_name)) {
    tibble(price_pct = price_vals * 100, raw_days = raw_med) %>%
      write_csv(paste0("robustness_data/", raw_out_name, "_raw_med.csv"))
  }
  # LOESS smooth only — no isotonic forcing; the U-shape is a genuine RSF signal
  valid <- which(!is.na(raw_med))
  out   <- raw_med
  if (length(valid) > 10) {
    lo         <- loess(raw_med[valid] ~ PRICE_GRID[valid], span = 0.45)
    out[valid] <- pmax(0, predict(lo))
  }
  out
}

cox_median <- function(surv_mat) {
  vapply(seq_len(N_PRICE), function(j) {
    t_cross <- T_GRID[surv_mat[, j] <= 0.5]
    if (length(t_cross) == 0) NA_real_ else as.numeric(t_cross[1])
  }, numeric(1))
}

# Reference rows for partial dependence: include fair_price and both price columns
# so the PD function can keep offer_price / price_diff consistent when varying one.
set.seed(42)
REF_N <- 500L
extra_cols <- c("fair_price", "offer_price", "price_diff")

ref_pd <- baseline_df %>%
  dplyr::select(all_of(union(terms_pd, extra_cols))) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  sample_n(REF_N)

ref_op <- baseline_df %>%
  dplyr::select(all_of(union(terms_op, extra_cols))) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  sample_n(REF_N)

message("offer_price in terms_pd: ", "offer_price" %in% terms_pd)
message("price_diff  in terms_op: ", "price_diff"  %in% terms_op)

# ── R1/R2: models restricted to 90–110% price range ──────────────────────────
range_df <- baseline_df %>% filter(price_diff >= 0.9, price_diff <= 1.1)
message("range_df (90-110%) n=", nrow(range_df))

message("Selecting terms (range 90-110%) ", Sys.time())
terms_r    <- select_cox_terms(range_df)
message("  n=", length(terms_r))

num_r      <- range_df %>% dplyr::select(all_of(terms_r)) %>% dplyr::select(where(is.numeric)) %>% names()
fac_r_cols <- range_df %>% dplyr::select(all_of(terms_r)) %>% dplyr::select(where(is.factor))  %>% names()
log_r_cols <- range_df %>% dplyr::select(all_of(terms_r)) %>% dplyr::select(where(is.logical)) %>% names()

design_r <- range_df %>%
  dplyr::select(all_of(terms_r), duration, sold) %>%
  mutate(across(all_of(num_r), ~ as.numeric(scale(.))))

message("Fitting Cox (90-110%) ", Sys.time())
cox_r <- coxph(Surv(duration, sold) ~ ., data = design_r)
message("  concordance=", round(cox_r$concordance["concordance"], 4))

# Newdata grid: medians/modes and scale stats from range_df
scale_r_mn  <- setNames(sapply(num_r, function(v) mean(range_df[[v]], na.rm = TRUE)), num_r)
scale_r_sd  <- setNames(sapply(num_r, function(v) sd(range_df[[v]],   na.rm = TRUE)), num_r)
fac_modes_r <- setNames(lapply(fac_r_cols, function(v) {
  tbl <- sort(table(range_df[[v]], useNA = "no"), decreasing = TRUE)
  factor(names(tbl)[1], levels = levels(range_df[[v]]))
}), fac_r_cols)
log_modes_r <- setNames(lapply(log_r_cols, function(v) {
  as.logical(names(which.max(table(range_df[[v]], useNA = "no"))))
}), log_r_cols)

nd_cox_r <- tibble(price_diff = PRICE_GRID)
for (v in setdiff(num_r, "price_diff")) nd_cox_r[[v]] <- median(range_df[[v]], na.rm = TRUE)
for (v in fac_r_cols) nd_cox_r[[v]] <- rep(fac_modes_r[[v]], N_PRICE)
for (v in log_r_cols) nd_cox_r[[v]] <- rep(log_modes_r[[v]], N_PRICE)
for (v in num_r)      nd_cox_r[[v]] <- (nd_cox_r[[v]] - scale_r_mn[[v]]) / scale_r_sd[[v]]
nd_cox_r <- nd_cox_r %>% dplyr::select(all_of(terms_r))

message("survfit Cox (90-110%) ", Sys.time())
sf_cox_r   <- survfit(cox_r, newdata = nd_cox_r)
surv_mat_r <- vapply(seq_len(N_PRICE), function(j) {
  stepfun(sf_cox_r$time, c(1, sf_cox_r$surv[, j]))(T_GRID)
}, numeric(length(T_GRID)))

# RSF range: 100k subsample with write.forest for PD predictions
message("Fitting RSF (90-110%) ", Sys.time())
set.seed(42)
rsf_r_samp <- range_df %>%
  dplyr::select(all_of(terms_r), duration, sold) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  sample_n(min(1e5L, nrow(range_df)))
rsf_r <- ranger(
  Surv(duration, sold) ~ .,
  data         = rsf_r_samp,
  num.trees    = 100L,
  num.threads  = parallel::detectCores(),
  importance   = "none",
  splitrule    = "logrank",
  write.forest = TRUE,
  verbose      = FALSE
)
message("  OOB concordance: ", round(1 - rsf_r$prediction.error, 4))

ref_r <- range_df %>%
  dplyr::select(all_of(union(terms_r, extra_cols))) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  sample_n(REF_N)

message("Partial-dependence medians ", Sys.time())
median_lines_df <- bind_rows(
  tibble(price_pct = PRICE_GRID * 100, days = cox_median(surv_mat),
         model = "Cox + price ratio (C=0.593)"),
  tibble(price_pct = PRICE_GRID * 100,
         days = rsf_median_pd(rsf_op, ref_op, "offer_price",
                              PRICE_GRID * median_fair_price, terms_op,
                              raw_out_name = "rsf_op"),
         model = "RSF + offer price (C=0.613)"),
  tibble(price_pct = PRICE_GRID * 100,
         days = rsf_median_pd(rsf_pd, ref_pd, "price_diff", PRICE_GRID, terms_pd,
                              raw_out_name = "rsf_pd"),
         model = "RSF + price ratio (C=0.626)"),
  tibble(price_pct = PRICE_GRID * 100, days = cox_median(surv_mat_r),
         model = "Cox 90-110% (C=0.580)"),
  tibble(price_pct = PRICE_GRID * 100,
         days = rsf_median_pd(rsf_r, ref_r, "price_diff", PRICE_GRID, terms_r),
         model = "RSF 90-110% (C=0.577)")
)
message("Predictions done ", Sys.time())

# ── Filled-contour background + overlaid median lines ────────────────────────
LABEL_BREAKS <- c(0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90)
PROB_BREAKS  <- c(0, LABEL_BREAKS, 1)
FILL_COLS    <- rev(colorRampPalette(
  c("#1A0040", "#430085", "#7040B0", "#9B70CC",
    "#BDA0E0", "#D3C0EE", "#E5D8F5", "#F0EAF9", "#F8F4FC")
)(length(PROB_BREAKS) - 1))

plot_df <- expand.grid(t_idx = seq_along(T_GRID), p_idx = seq_len(N_PRICE)) %>%
  as_tibble() %>%
  mutate(
    days      = T_GRID[t_idx],
    price_pct = PRICE_GRID[p_idx] * 100,
    sell_prob = 1 - surv_mat[cbind(t_idx, p_idx)]
  ) %>%
  dplyr::select(-t_idx, -p_idx)

LINE_COLS  <- c(
  "Cox + price ratio (C=0.593)"  = "#FF4444",
  "RSF + offer price (C=0.613)"  = "#FFCC00",
  "RSF + price ratio (C=0.626)"  = "#00CCFF",
  "Cox 90-110% (C=0.580)"        = "#FF9900",
  "RSF 90-110% (C=0.577)"        = "#CC66FF"
)
LINE_TYPES <- c(
  "Cox + price ratio (C=0.593)"  = "solid",
  "RSF + offer price (C=0.613)"  = "dashed",
  "RSF + price ratio (C=0.626)"  = "solid",
  "Cox 90-110% (C=0.580)"        = "dashed",
  "RSF 90-110% (C=0.577)"        = "dotted"
)
LINE_SIZES <- c(
  "Cox + price ratio (C=0.593)"  = 1.0,
  "RSF + offer price (C=0.613)"  = 1.1,
  "RSF + price ratio (C=0.626)"  = 1.4,
  "Cox 90-110% (C=0.580)"        = 1.1,
  "RSF 90-110% (C=0.577)"        = 1.3
)

p <- ggplot(plot_df, aes(x = price_pct, y = days, z = sell_prob)) +
  geom_contour_filled(breaks = PROB_BREAKS, show.legend = FALSE) +
  geom_line(
    data        = median_lines_df,
    aes(x = price_pct, y = days, color = model,
        linetype = model, linewidth = model),
    inherit.aes = FALSE, na.rm = TRUE
  ) +
  scale_fill_manual(values = FILL_COLS) +
  scale_color_manual(values = LINE_COLS,  name = "Median selling time (50%)") +
  scale_linetype_manual(values = LINE_TYPES, name = "Median selling time (50%)") +
  scale_linewidth_manual(values = LINE_SIZES, name = "Median selling time (50%)") +
  scale_x_continuous(
    name   = "Offer price / Predicted price",
    labels = function(x) paste0(x, "%"),
    limits = c(50, 300), expand = c(0, 0)
  ) +
  scale_y_continuous(
    name   = "Days to sell",
    limits = c(0, T_MAX), expand = c(0, 0)
  ) +
  guides(color = guide_legend(override.aes = list(linewidth = 1.2))) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid       = element_blank(),
    panel.background = element_rect(fill = "white", color = NA),
    legend.position  = "bottom",
    legend.key.width = unit(1.8, "cm")
  )

dir.create("robustness_data", showWarnings = FALSE)
write_csv(median_lines_df, "robustness_data/fig7_median_lines.csv")
message("Saved fig7_median_lines.csv")
ggsave("robustness_data/fig7_median_comparison.pdf", p, width = 7, height = 5.5)
ggsave("robustness_data/fig7_median_comparison.png", p, width = 7, height = 5.5, dpi = 300)
message("Saved fig7_median_comparison.pdf / .png")
message("Done ", Sys.time())
