library(tidyverse)
library(survival)
library(glmnet)
library(aorsf)

# Load only the project's established NiceName() translation function. The
# utility file also attaches optional plotting packages, so evaluate just the
# function definition rather than sourcing the whole file.
utility_exprs <- as.list(parse(file = "codes_1/utils.R"))
nice_expr <- utility_exprs[[which(vapply(utility_exprs, function(expr) {
  is.call(expr) && identical(expr[[1]], as.name("<-")) &&
    identical(expr[[2]], as.name("NiceName"))
}, logical(1)))[1]]]
eval(nice_expr, envir = .GlobalEnv)

translate_term <- function(term) {
  raw <- stringr::str_remove(as.character(term), "TRUE$")
  keyed <- NiceName(raw, .rmTRUE = FALSE, as_sentence = FALSE)
  label <- stringr::str_to_sentence(dplyr::case_when(
    raw == "price_diff" ~ "Price-to-value",
    raw == "vonohorog" ~ "tow hitch",
    raw == "utasoldali_legzsak" ~ "passenger airbag",
    raw == "tolatoradar" ~ "rear parking radar",
    raw == "sebessegfuggo_szervokormany" ~ "speed-dependent power steering",
    raw == "hutheto_kesztyutarto" ~ "cooled glove compartment",
    raw == "hifi" ~ "hi-fi system",
    raw == "gps_navigacio" ~ "GPS navigation",
    raw == "elektromos_ulesallitas_utasoldal" ~ "electric passenger seat",
    raw == "asr_kiporgesgatlo" ~ "ASR traction control",
    raw == "bor_belso" ~ "leather interior",
    raw == "motorbeszamitas_lehetseges" ~ "vehicle trade-in possible",
    raw == "ads_adaptiv_lengescsillapito" ~ "adaptive damping",
    stringr::str_detect(raw, "^muszaki_vizsga_ervenyes") ~ stringr::str_c(
      "MOT validity: ", stringr::str_remove(raw, "^muszaki_vizsga_ervenyes")
    ),
    TRUE ~ keyed
  ))
  label <- stringr::str_replace_all(label, regex("\\bhungary\\b", ignore_case = TRUE), "Hungary")
  if_else(raw == "price_diff", "Price-to-value", label)
}

# Redraw the manuscript figures using the C2 right-censored baseline.
#
# Figure 5: Cox C-index/lambda tuning for S1.
# Figure 6: Cox coefficients for the baseline and R1.
# Figure 7: R1/R2 price experiments over the same 200 observed vehicles,
# restricted to the 5th--95th percentile interval.
#
# The expensive full-sample R2 forest is not refit here. Its saved forest is
# reused for the same observed-vehicle price experiment.

dir.create("robustness_data", showWarnings = FALSE)

message("Loading C2 survival data ", Sys.time())
load("data/surv_raw_df.RData")
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

baseline_df_full <- bind_rows(
  mutate(surv_raw_df, sold = TRUE) %>% mutate(across(where(is.factor), as.character)),
  censored_pop_df %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
rm(censored_pop_df, surv_raw_df)
invisible(gc())

# 5-95% quantiles computed on the UNFILTERED population, matching
# robustness/19_price_range_90_110.R and robustness/23_rsf_range_full_fit.R
# exactly -- computing them after the duration>0 filter shifts the interval
# boundaries just enough to select a different LASSO term set than script
# 23's saved forest was trained on, which then fails the identical-terms
# check below.
q05 <- as.numeric(quantile(baseline_df_full$price_diff, 0.05, na.rm = TRUE))
q95 <- as.numeric(quantile(baseline_df_full$price_diff, 0.95, na.rm = TRUE))

# Match codes_1/survival_model.R's main Cox model, which excludes
# duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
baseline_df <- baseline_df_full %>% filter(duration > 0)
range_df <- baseline_df_full %>% filter(price_diff >= q05, price_diff <= q95) %>% filter(duration > 0)
rm(baseline_df_full); invisible(gc())
message(sprintf("C2 n=%d; R1 n=%d; interval=%.4f--%.4f", nrow(baseline_df),
                nrow(range_df), q05, q95))

fit_cox_cv <- function(.data, seed = 123L, n_cv = 1e4) {
  set.seed(seed)
  feat_cols <- setdiff(names(.data), NON_PREDICTOR_COLS)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv <- cv_df %>%
    dplyr::select(all_of(feat_cols)) %>%
    recipes::recipe() %>%
    recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>%
    recipes::juice() %>%
    as.matrix()
  y_cv <- cv_df %>% transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% dplyr::select(all_of(feat_cols))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = as.integer(sold)) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se) %>%
    broom::tidy() %>%
    pull(term)
  list(cvfit = cvfit, terms = fit_1se)
}

fit_standardised_cox <- function(.data, terms) {
  numeric_terms <- .data %>% dplyr::select(all_of(terms)) %>%
    dplyr::select(where(is.numeric)) %>% names()
  design <- .data %>% dplyr::select(all_of(terms), duration, sold)
  design <- design %>% mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))
  coxph(Surv(duration, sold) ~ ., data = design)
}

message("Fitting baseline and R1 Cox models ", Sys.time())
cv_s1 <- fit_cox_cv(baseline_df)
cv_r1 <- fit_cox_cv(range_df)
terms_s1 <- cv_s1$terms
terms_r1 <- cv_r1$terms
cox_s1 <- fit_standardised_cox(baseline_df, terms_s1)
cox_r1 <- fit_standardised_cox(range_df, terms_r1)

# ── Figure 5: Cox C-index as a function of lambda (S1) ───────────────────────
cv_plot_df <- tibble(
  lambda = cv_s1$cvfit$lambda,
  c_index = cv_s1$cvfit$cvm,
  lower = cv_s1$cvfit$cvlo,
  upper = cv_s1$cvfit$cvup
)
p5 <- ggplot(cv_plot_df, aes(x = lambda, y = c_index)) +
  geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#FF9999", alpha = 0.35) +
  geom_line(color = "#D62728", linewidth = 0.9) +
  geom_vline(xintercept = cv_s1$cvfit$lambda.min, linetype = "dotted") +
  geom_vline(xintercept = cv_s1$cvfit$lambda.1se, linetype = "dashed") +
  scale_x_log10() +
  labs(x = expression(lambda), y = "Cross-validated concordance index",
       subtitle = "Dotted: lambda.min; dashed: lambda.1se") +
  theme_bw()

ggsave("robustness_data/fig5_cox_cv_lambda.pdf", p5, width = 7, height = 5)
ggsave("robustness_data/fig5_cox_cv_lambda.png", p5, width = 7, height = 5, dpi = 300)

# ── Figure 6: coefficient comparison Baseline vs R1 ──────────────────────────
coef_s1 <- broom::tidy(cox_s1, conf.int = TRUE) %>% mutate(model = "S1")
coef_r1 <- broom::tidy(cox_r1, conf.int = TRUE) %>% mutate(model = "R1")
coef_plot_df <- bind_rows(coef_s1, coef_r1) %>%
  filter(term %in% intersect(coef_s1$term, coef_r1$term),
         !is.na(estimate), !is.na(conf.low), !is.na(conf.high)) %>%
  mutate(term = as.character(term),
         # Factor dummy labels in the original data end in _TRUE. The TRUE
         # suffix is an encoding artifact, not part of the variable name.
         term = translate_term(term),
         model = recode(model, S1 = "Baseline", R1 = "Inter-ventile"))

p6 <- ggplot(coef_plot_df, aes(y = term, color = model)) +
  geom_vline(xintercept = 0, color = "grey60") +
  geom_point(aes(x = estimate), position = position_dodge(width = 0.5), alpha = 0.8) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                position = position_dodge(width = 0.5), alpha = 0.8) +
  scale_color_manual(values = c("Baseline" = "#D62728", "Inter-ventile" = "#1F77B4")) +
  labs(x = "Estimated coefficient", y = "Term", color = "Model") +
  theme_bw() +
  theme(legend.position = "bottom", axis.text.y = element_text(size = 7),
        plot.margin = margin(5.5, 5.5, 5.5, 35))

ggsave("robustness_data/fig6_cox_coefficients_S1_R1.pdf", p6, width = 8, height = 11)
ggsave("robustness_data/fig6_cox_coefficients_S1_R1.png", p6, width = 8, height = 11, dpi = 300)

# ── Figure 7: R1/R2 only, on the estimated 5--95% support ────────────────────
line_cols <- c(R1 = "#FF9900", R2 = "#CC66FF")
line_types <- c(R1 = "dashed", R2 = "dotted")

# Use the same 200 observed vehicles for both models. All vehicle features are
# held fixed; only offer_price and price_diff change with the price grid.
trim_grid <- seq(q05, q95, length.out = 101)
set.seed(20260718L)
reference_df <- range_df %>% sample_n(min(200L, nrow(range_df)))

make_vehicle_grid <- function(reference_data, terms, price_grid) {
  grid <- reference_data %>%
    dplyr::select(id, fair_price, all_of(terms)) %>%
    tidyr::uncount(length(price_grid), .id = "grid_id") %>%
    group_by(id) %>%
    mutate(price_ratio = rep(price_grid, length.out = n())) %>%
    ungroup() %>%
    mutate(price_diff = price_ratio)
  if ("offer_price" %in% terms) {
    grid <- grid %>% mutate(offer_price = price_ratio * fair_price)
  }
  grid %>% dplyr::select(all_of(terms))
}

make_full_vehicle_grid <- function(reference_data, price_grid) {
  grid <- reference_data %>%
    dplyr::select(-any_of(c("duration", "sold"))) %>%
    tidyr::uncount(length(price_grid), .id = "grid_id") %>%
    group_by(id) %>%
    mutate(price_ratio = rep(price_grid, length.out = n())) %>%
    ungroup() %>%
    mutate(price_diff = price_ratio)
  if ("offer_price" %in% names(grid)) {
    grid <- grid %>% mutate(offer_price = price_ratio * fair_price)
  }
  grid %>% dplyr::select(-any_of(c("price_ratio", "grid_id")))
}

standardise_newdata <- function(newdata, training_data, terms) {
  numeric_terms <- training_data %>% dplyr::select(all_of(terms)) %>%
    dplyr::select(where(is.numeric)) %>% names()
  newdata %>% mutate(across(all_of(numeric_terms), ~ {
    (as.numeric(.x) - mean(training_data[[cur_column()]], na.rm = TRUE)) /
      sd(training_data[[cur_column()]], na.rm = TRUE)
  }))
}

vehicle_grid_s1 <- make_full_vehicle_grid(reference_df, trim_grid) %>%
  standardise_newdata(baseline_df, terms_s1)
vehicle_grid_r2 <- make_vehicle_grid(reference_df, terms_r1, trim_grid)

# R2's RSF forest is reused from robustness/23_rsf_range_full_fit.R rather
# than refit here: an aorsf (oblique RSF) fit on the FULL range_df (~434,512
# rows after the duration>0 filter aorsf requires), at hyperparameters tuned
# directly on that full sample (robustness/25_aorsf_range_full_population_tuning.R).
# Previously this fit used ranger on only a 60,000-row subsample of range_df
# (full-sample ranger fits were intractable/OOM-prone at this n -- see
# robustness/22_rsf_full_population_fit.R's repeated OOM history) -- switching
# to aorsf makes a genuine full-sample fit (and thus full-sample predictions
# for this figure) tractable. See script 23 for the engine/tuning rationale.
rsf_r2_path       <- "robustness_data/23_rsf_range_full_forest.rds"
rsf_r2_terms_path <- "robustness_data/23_rsf_range_full_forest_terms.rds"
stopifnot(file.exists(rsf_r2_path), file.exists(rsf_r2_terms_path))
message("Loading R2 aorsf forest from script 23 ", Sys.time())
rsf_r2       <- readRDS(rsf_r2_path)
terms_r2_fit <- readRDS(rsf_r2_terms_path)
stopifnot(identical(sort(terms_r2_fit), sort(terms_r1)))
message("R2 RSF (aorsf) loaded; OOB concordance=",
        round(rsf_r2$eval_oobag$stat_values[length(rsf_r2$eval_oobag$stat_values)], 4))

t_grid <- 0:300
cox_baseline <- basehaz(cox_r1, centered = FALSE)
cox_survival <- vapply(seq_along(trim_grid), function(j) {
  rows <- seq(j, nrow(vehicle_grid_s1), by = length(trim_grid))
  lp <- predict(cox_r1, newdata = vehicle_grid_s1[rows, , drop = FALSE], type = "lp")
  h0 <- stepfun(cox_baseline$time, c(0, cox_baseline$hazard))(t_grid)
  rowMeans(exp(-outer(h0, exp(lp))))
}, numeric(length(t_grid)))
# aorsf's predict(pred_type="surv", pred_horizon=t_grid) returns survival
# probabilities evaluated directly at t_grid (one row per observation, one
# column per horizon) -- no stepfun interpolation needed, unlike ranger's
# predict() (which returns a per-observation unique-death-times grid).
# aorsf's forest (script 23) was trained with logical columns converted to
# factor (aorsf doesn't accept logical predictors) and factor levels dropped
# to those actually observed in range_df (duration>0) -- new_data must match
# both the type and the exact level set, or predict() errors on unseen levels.
range_df_fct_ref <- range_df %>%
  filter(duration > 0) %>%
  dplyr::select(all_of(terms_r1)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  mutate(across(where(is.logical), as.factor))
vehicle_grid_r2_aorsf <- vehicle_grid_r2 %>%
  mutate(across(where(is.logical), as.factor)) %>%
  mutate(across(where(is.factor), ~ factor(as.character(.x), levels = levels(range_df_fct_ref[[cur_column()]]))))
r2_pred_mat <- predict(rsf_r2, new_data = vehicle_grid_r2_aorsf, pred_type = "surv", pred_horizon = t_grid)
surv_mat_r2 <- vapply(seq_along(trim_grid), function(j) {
  rows <- seq(j, nrow(vehicle_grid_r2), by = length(trim_grid))
  colMeans(r2_pred_mat[rows, , drop = FALSE])
}, numeric(length(t_grid)))
median_from_survival <- function(survival_matrix) {
  apply(survival_matrix, 2, function(survival_curve) {
    crossing_idx <- which(survival_curve <= 0.5)[1]
    if (is.na(crossing_idx)) {
      return(NA_real_)
    }
    if (crossing_idx == 1L) {
      return(t_grid[[1]])
    }
    t_before <- t_grid[[crossing_idx - 1L]]
    t_after <- t_grid[[crossing_idx]]
    s_before <- survival_curve[[crossing_idx - 1L]]
    s_after <- survival_curve[[crossing_idx]]
    if (s_before == s_after) {
      return(t_after)
    }
    t_before + (0.5 - s_before) * (t_after - t_before) /
      (s_after - s_before)
  })
}
fig7_lines <- bind_rows(
  tibble(price_pct = trim_grid * 100, days = median_from_survival(cox_survival), model = "R1"),
  tibble(price_pct = trim_grid * 100, days = median_from_survival(surv_mat_r2), model = "R2")
)
contour_df <- expand.grid(t_idx = seq_along(t_grid), p_idx = seq_along(trim_grid)) %>%
  as_tibble() %>%
  mutate(days = t_grid[t_idx], price_pct = trim_grid[p_idx] * 100,
         sell_prob = 1 - surv_mat_r2[cbind(t_idx, p_idx)]) %>%
  dplyr::select(-t_idx, -p_idx)

label_breaks <- c(0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9)
prob_breaks <- c(0, label_breaks, 1)
fill_cols <- rev(colorRampPalette(c(
  "#1A0040", "#430085", "#7040B0", "#9B70CC", "#BDA0E0",
  "#D3C0EE", "#E5D8F5", "#F0EAF9", "#F8F4FC"
))(length(prob_breaks) - 1))

# Labels belong to the shaded sale-probability regions, not to model lines.
label_x_positions <- c(93, 95, 97, 99, 101, 103, 106, 109)
contour_labels <- purrr::map2_dfr(label_breaks, label_x_positions,
  function(probability, label_x) {
    x_value <- contour_df$price_pct[[which.min(abs(contour_df$price_pct - label_x))]]
    row <- contour_df %>%
      filter(price_pct == x_value) %>%
      slice_min(abs(sell_prob - probability), n = 1, with_ties = FALSE)
    tibble(price_pct = x_value, days = row$days,
           label = scales::percent(probability, accuracy = 1))
  }) %>%
  filter(days >= 6, days <= 30)
edge_labels <- tibble(
  price_pct = c(q05, q95) * 100,
  days = c(29.2, 29.2),
  label = sprintf("%.3f", c(q05, q95)),
  hjust = c(0, 1)
)

p7 <- ggplot(contour_df, aes(x = price_pct, y = days, z = sell_prob)) +
  geom_contour_filled(breaks = prob_breaks, show.legend = FALSE) +
  geom_line(data = fig7_lines,
            aes(x = price_pct, y = days, color = model, linetype = model),
            inherit.aes = FALSE, linewidth = 1.1, na.rm = TRUE) +
  geom_text(data = contour_labels,
            aes(x = price_pct, y = days, label = label),
            inherit.aes = FALSE, color = "white", fontface = "bold",
            size = 3, show.legend = FALSE) +
  geom_text(data = edge_labels,
            aes(x = price_pct, y = days, label = label, hjust = hjust),
            inherit.aes = FALSE, color = "grey20", size = 3,
            show.legend = FALSE) +
  scale_fill_manual(values = fill_cols) +
  scale_color_manual(values = line_cols) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = "Offer price / Predicted price",
                     labels = function(x) paste0(x, "%"),
                     limits = c(q05 * 100, q95 * 100), expand = c(0, 0)) +
  scale_y_continuous(name = "Days to sell", expand = c(0, 0)) +
  coord_cartesian(ylim = c(5, 30), clip = "on") +
  labs(color = "Model", linetype = "Model") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank(), legend.position = "bottom")

write_csv(fig7_lines, "robustness_data/fig7_median_lines_5models_trimmed.csv")
ggsave("robustness_data/fig7_median_comparison_trimmed.pdf", p7, width = 7, height = 5.5)
ggsave("robustness_data/fig7_median_comparison_trimmed.png", p7, width = 7, height = 5.5, dpi = 300)
ggsave("robustness_data/fig7_median_comparison.pdf", p7, width = 7, height = 5.5)
ggsave("robustness_data/fig7_median_comparison.png", p7, width = 7, height = 5.5, dpi = 300)

write_lines(c(
  "Figure redraw note",
  sprintf("All displayed curves are restricted to the C2 price_diff 5th--95th interval: %.6f--%.6f.", q05, q95),
  "Figure 5 shows the S1 Cox C-index/lambda cross-validation curve.",
  "Figure 6 compares baseline and inter-ventile Cox coefficients; TRUE suffixes are removed from term labels.",
  "Figure 7 includes only R1 and R2 model lines; sale-probability percentages are labelled inside the shaded regions.",
  sprintf("The displayed range edges are the 5th and 95th percentiles: %.3f and %.3f.", q05, q95)
), "robustness_data/20_redraw_figures_note.txt")
message("Saved updated Figures 5, 6, and 7 ", Sys.time())
