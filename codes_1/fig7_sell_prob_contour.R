library(tidyverse)
library(survival)
library(glmnet)

# Replicate Figure 7: probability of selling as a function of the price-to-value
# ratio (x) and days on market (y).
# Numeric predictors are fixed at their medians; factors/logicals at their modes.
# Survival curves are computed using the C2 (right-censored) Cox model with
# LASSO-selected terms, consistent with the robustness pipeline.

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

# LASSO term selection (identical to C2 baseline in other robustness scripts)
select_cox_terms <- function(.data, seed = 123L, n_cv = 1e4) {
  set.seed(seed)
  feat_cols <- setdiff(names(.data), NON_PREDICTOR_COLS)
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

message("Selecting Cox terms ", Sys.time())
cox_terms    <- select_cox_terms(baseline_df)
numeric_terms <- baseline_df %>% dplyr::select(all_of(cox_terms)) %>% dplyr::select(where(is.numeric)) %>% names()
message("  n_terms=", length(cox_terms), " numeric=", length(numeric_terms))

# Save standardisation stats (training-sample mean/SD for each numeric predictor)
scale_mn <- setNames(
  sapply(numeric_terms, function(v) mean(baseline_df[[v]], na.rm = TRUE)),
  numeric_terms
)
scale_sd <- setNames(
  sapply(numeric_terms, function(v) sd(baseline_df[[v]], na.rm = TRUE)),
  numeric_terms
)

# Fit Cox on standardised baseline
design_df <- baseline_df %>%
  dplyr::select(all_of(cox_terms), duration, sold) %>%
  mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))

message("Fitting Cox model ", Sys.time())
cox_fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
message("  concordance=", round(cox_fit$concordance["concordance"], 4))

# --- Build median/mode baseline row (raw, pre-standardisation) ----------------
fac_terms <- design_df %>% dplyr::select(all_of(cox_terms)) %>% dplyr::select(where(is.factor))  %>% names()
log_terms  <- design_df %>% dplyr::select(all_of(cox_terms)) %>% dplyr::select(where(is.logical)) %>% names()

# Medians of numeric terms (in original scale from baseline_df)
num_medians <- setNames(
  sapply(numeric_terms, function(v) median(baseline_df[[v]], na.rm = TRUE)),
  numeric_terms
)
# Modes of factor terms (preserving levels)
fac_modes <- setNames(
  lapply(fac_terms, function(v) {
    tbl <- sort(table(baseline_df[[v]], useNA = "no"), decreasing = TRUE)
    factor(names(tbl)[1], levels = levels(baseline_df[[v]]))
  }),
  fac_terms
)
# Modes of logical terms
log_modes <- setNames(
  lapply(log_terms, function(v) {
    as.logical(names(which.max(table(baseline_df[[v]], useNA = "no"))))
  }),
  log_terms
)

# --- Price-to-value grid (50 % to 300 %) --------------------------------------
PRICE_GRID <- seq(0.50, 3.00, length.out = 101)
N_PRICE    <- length(PRICE_GRID)

# Build newdata: one row per price point, all other terms at median/mode
nd_raw <- tibble(price_diff = PRICE_GRID)
for (v in setdiff(numeric_terms, "price_diff")) nd_raw[[v]] <- num_medians[[v]]
for (v in fac_terms)  nd_raw[[v]] <- rep(fac_modes[[v]],  N_PRICE)
for (v in log_terms)  nd_raw[[v]] <- rep(log_modes[[v]],  N_PRICE)

# Standardise numeric columns
nd_scaled <- nd_raw
for (v in numeric_terms) nd_scaled[[v]] <- (nd_raw[[v]] - scale_mn[[v]]) / scale_sd[[v]]
nd_scaled <- nd_scaled %>% dplyr::select(all_of(cox_terms))

# --- Run survfit across the full price grid -----------------------------------
message("Running survfit (", N_PRICE, " price points) ", Sys.time())
sf <- survfit(cox_fit, newdata = nd_scaled)
message("Survfit done ", Sys.time())

# Extract survival probabilities onto a daily time grid (0 to 300 days)
T_MAX  <- 300L
T_GRID <- 0L:T_MAX

# sf$surv: matrix [n_event_times, N_PRICE]; step-interpolate to T_GRID
surv_mat <- vapply(seq_len(N_PRICE), function(j) {
  sfj <- stepfun(sf$time, c(1, sf$surv[, j]))
  sfj(T_GRID)
}, numeric(length(T_GRID)))
# surv_mat[t_idx, p_idx] = S(T_GRID[t_idx] | price_diff = PRICE_GRID[p_idx])

# --- Build long data frame for ggplot -----------------------------------------
plot_df <- expand.grid(
  t_idx = seq_along(T_GRID),
  p_idx = seq_len(N_PRICE)
) %>%
  as_tibble() %>%
  mutate(
    days      = T_GRID[t_idx],
    price_pct = PRICE_GRID[p_idx] * 100,
    sell_prob = 1 - surv_mat[cbind(t_idx, p_idx)]
  ) %>%
  dplyr::select(-t_idx, -p_idx)

LABEL_BREAKS <- c(0.20, 0.30, 0.40, 0.50, 0.60, 0.70, 0.80, 0.90)

# --- Compute label positions: one point per contour, spread across x ----------
# For each probability p, find where the contour crosses at a reference time t
# chosen to spread labels naturally across the visible area.
REF_DAYS <- c(5, 8, 12, 20, 35, 55, 90, 140)   # one per LABEL_BREAKS (20–90 %)

label_df <- purrr::map2_dfr(LABEL_BREAKS, REF_DAYS, function(p, ref_t) {
  t_idx <- which.min(abs(T_GRID - ref_t))
  probs  <- 1 - surv_mat[t_idx, ]           # sell_prob at ref_t across price grid
  j      <- which(probs >= p)[1]            # leftmost price where prob >= p
  if (is.na(j) || j > N_PRICE) return(NULL)
  tibble(
    prob      = p,
    days      = T_GRID[t_idx],
    price_pct = PRICE_GRID[j] * 100,
    label     = paste0(round(p * 100), "%")
  )
})

# --- Figure 7 contour plot ----------------------------------------------------
PROB_BREAKS <- c(0, LABEL_BREAKS, 1)

# Colour ramp: pale/white (low probability) -> dark violet (high probability)
# Reversed vs. a typical scale so dark = "many cars have sold" (matches paper)
FILL_COLS <- rev(colorRampPalette(
  c("#1A0040", "#430085", "#7040B0", "#9B70CC",
    "#BDA0E0", "#D3C0EE", "#E5D8F5", "#F0EAF9", "#F8F4FC")
)(length(PROB_BREAKS) - 1))

p <- ggplot(plot_df, aes(x = price_pct, y = days, z = sell_prob)) +
  geom_contour_filled(breaks = PROB_BREAKS, show.legend = FALSE) +
  geom_contour(
    breaks    = setdiff(LABEL_BREAKS, 0.5),
    color     = "white", linewidth = 0.35, alpha = 0.7
  ) +
  geom_contour(breaks = 0.5, color = "red", linewidth = 0.9) +
  geom_text(
    data        = label_df,
    aes(x = price_pct, y = days, label = label),
    inherit.aes = FALSE,
    color       = "white", size = 3, fontface = "bold",
    hjust = 0, nudge_x = 3, nudge_y = 2
  ) +
  scale_fill_manual(values = FILL_COLS) +
  scale_x_continuous(
    name   = "Offer price / Predicted price",
    labels = function(x) paste0(x, "%"),
    limits = c(50, 300),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    name   = "Days to sell",
    limits = c(0, T_MAX),
    expand = c(0, 0)
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid       = element_blank(),
    panel.background = element_rect(fill = "white", color = NA)
  )

dir.create("robustness_data", showWarnings = FALSE)
ggsave("robustness_data/fig7_sell_prob_contour.pdf", p, width = 7, height = 5)
ggsave("robustness_data/fig7_sell_prob_contour.png", p, width = 7, height = 5, dpi = 300)
message("Saved fig7_sell_prob_contour.pdf / .png")
message("Done ", Sys.time())
