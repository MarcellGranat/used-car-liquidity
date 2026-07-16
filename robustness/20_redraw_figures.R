library(tidyverse)
library(survival)
library(glmnet)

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
  stringr::str_to_sentence(dplyr::case_when(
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
}

# Redraw the manuscript figures using the C2 right-censored baseline.
#
# Figure 5: Cox C-index/lambda tuning for S1.
# Figure 6: Cox coefficients for S1 and R1.
# Figure 7: the five-model median comparison, restricted to that same
# 5th--95th percentile interval; S1 is evaluated at every 0.01 ratio.
#
# The expensive full-sample R2 forest is not refit here. Its already-computed
# partial-dependence medians are read from fig7_median_lines_5models.csv.

dir.create("robustness_data", showWarnings = FALSE)

message("Loading C2 survival data ", Sys.time())
load("data/surv_raw_df.RData")
censored_pop_df <- readRDS("robustness_data/censored_pop_knn_df.rds")

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

baseline_df <- bind_rows(
  mutate(surv_raw_df, sold = TRUE) %>% mutate(across(where(is.factor), as.character)),
  censored_pop_df %>% mutate(across(where(is.factor), as.character))
) %>%
  mutate(across(where(is.character) & !any_of("id"), as.factor)) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
rm(censored_pop_df, surv_raw_df)
invisible(gc())

q05 <- as.numeric(quantile(baseline_df$price_diff, 0.05, na.rm = TRUE))
q95 <- as.numeric(quantile(baseline_df$price_diff, 0.95, na.rm = TRUE))
range_df <- baseline_df %>% filter(price_diff >= q05, price_diff <= q95)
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

message("Fitting S1 and R1 Cox models ", Sys.time())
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

# ── Figure 6: coefficient comparison S1 vs R1 ────────────────────────────────
coef_s1 <- broom::tidy(cox_s1, conf.int = TRUE) %>% mutate(model = "S1")
coef_r1 <- broom::tidy(cox_r1, conf.int = TRUE) %>% mutate(model = "R1")
coef_plot_df <- bind_rows(coef_s1, coef_r1) %>%
  filter(term %in% intersect(coef_s1$term, coef_r1$term),
         !is.na(estimate), !is.na(conf.low), !is.na(conf.high)) %>%
  mutate(term = as.character(term),
         # Factor dummy labels in the original data end in _TRUE. The TRUE
         # suffix is an encoding artifact, not part of the variable name.
         term = translate_term(term),
         model = recode(model, S1 = "Cox (S1)", R1 = "Cox / Inter-ventile (R1)"))

p6 <- ggplot(coef_plot_df, aes(y = term, color = model)) +
  geom_vline(xintercept = 0, color = "grey60") +
  geom_point(aes(x = estimate), position = position_dodge(width = 0.5), alpha = 0.8) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high),
                position = position_dodge(width = 0.5), alpha = 0.8) +
  scale_color_manual(values = c("Cox (S1)" = "#D62728", "Cox / Inter-ventile (R1)" = "#1F77B4")) +
  labs(x = "Estimated coefficient", y = "Term", color = "Model") +
  theme_bw() +
  theme(legend.position = "bottom", axis.text.y = element_text(size = 7),
        plot.margin = margin(5.5, 5.5, 5.5, 35))

ggsave("robustness_data/fig6_cox_coefficients_S1_R1.pdf", p6, width = 8, height = 11)
ggsave("robustness_data/fig6_cox_coefficients_S1_R1.png", p6, width = 8, height = 11, dpi = 300)

# ── Figure 7: all models, but only on the estimated 5--95% support ───────────
fig7_lines <- read_csv("robustness_data/fig7_median_lines_5models.csv", show_col_types = FALSE) %>%
  filter(model %in% c("S3", "S4", "R1", "R2"),
         price_pct >= q05 * 100, price_pct <= q95 * 100)

line_cols <- c(S1 = "#FF4444", S4 = "#FFCC00", S3 = "#00CCFF",
               R1 = "#FF9900", R2 = "#CC66FF")
line_types <- c(S1 = "solid", S4 = "dashed", S3 = "solid",
                R1 = "dashed", R2 = "dotted")

# Recreate the S1 filled contour on the same trimmed x-support. This avoids
# refitting the expensive R2 forest while preserving Figure 7's original
# probability background and adding the cached full-sample R2 median line.
trim_grid <- seq(q05, q95, length.out = 101)
decimal_grid <- seq(ceiling(q05 * 100) / 100,
                    floor(q95 * 100) / 100, by = 0.01)
num_s1 <- baseline_df %>% dplyr::select(all_of(terms_s1)) %>%
  dplyr::select(where(is.numeric)) %>% names()
fac_s1 <- baseline_df %>% dplyr::select(all_of(terms_s1)) %>%
  dplyr::select(where(is.factor)) %>% names()
log_s1 <- baseline_df %>% dplyr::select(all_of(terms_s1)) %>%
  dplyr::select(where(is.logical)) %>% names()
make_s1_newdata <- function(price_grid) {
  nd <- tibble(price_diff = price_grid)
  for (v in setdiff(num_s1, "price_diff")) nd[[v]] <- median(baseline_df[[v]], na.rm = TRUE)
  for (v in fac_s1) {
    tab <- sort(table(baseline_df[[v]], useNA = "no"), decreasing = TRUE)
    nd[[v]] <- factor(rep(names(tab)[1], length(price_grid)), levels = levels(baseline_df[[v]]))
  }
  for (v in log_s1) {
    mode_v <- names(which.max(table(baseline_df[[v]], useNA = "no")))
    nd[[v]] <- as.logical(rep(mode_v, length(price_grid)))
  }
  for (v in num_s1) {
    nd[[v]] <- (nd[[v]] - mean(baseline_df[[v]], na.rm = TRUE)) /
      sd(baseline_df[[v]], na.rm = TRUE)
  }
  nd %>% dplyr::select(all_of(terms_s1))
}

nd_s1 <- make_s1_newdata(trim_grid)
sf_s1 <- survfit(cox_s1, newdata = nd_s1 %>% dplyr::select(all_of(terms_s1)))
t_grid <- 0:300
surv_mat_s1 <- vapply(seq_len(ncol(sf_s1$surv)), function(j) {
  stepfun(sf_s1$time, c(1, sf_s1$surv[, j]))(t_grid)
}, numeric(length(t_grid)))
contour_df <- expand.grid(t_idx = seq_along(t_grid), p_idx = seq_along(trim_grid)) %>%
  as_tibble() %>%
  mutate(days = t_grid[t_idx], price_pct = trim_grid[p_idx] * 100,
         sell_prob = 1 - surv_mat_s1[cbind(t_idx, p_idx)]) %>%
  dplyr::select(-t_idx, -p_idx)

sf_s1_decimal <- survfit(cox_s1, newdata = make_s1_newdata(decimal_grid))
median_from_survfit <- function(sf, n_curves) {
  vapply(seq_len(n_curves), function(j) {
    crossing <- t_grid[sf$surv[, j] <= 0.5]
    if (length(crossing) == 0) NA_real_ else crossing[1]
  }, numeric(1))
}
s1_decimal <- tibble(
  price_diff = decimal_grid,
  price_pct = decimal_grid * 100,
  days = median_from_survfit(sf_s1_decimal, length(decimal_grid)),
  model = "S1",
  label = sprintf("%.2f", decimal_grid)
)
fig7_lines <- bind_rows(fig7_lines, s1_decimal %>% dplyr::select(price_pct, days, model))
median_annotations <- fig7_lines %>%
  filter(model %in% c("R1", "R2")) %>%
  group_by(model) %>%
  slice_min(abs(price_pct - 100), n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  mutate(price_pct = 100,
         label = sprintf("%s median: %.1f days", model, days))
label_breaks <- c(0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9)
prob_breaks <- c(0, label_breaks, 1)
fill_cols <- rev(colorRampPalette(c(
  "#1A0040", "#430085", "#7040B0", "#9B70CC", "#BDA0E0",
  "#D3C0EE", "#E5D8F5", "#F0EAF9", "#F8F4FC"
))(length(prob_breaks) - 1))

p7 <- ggplot(contour_df, aes(x = price_pct, y = days, z = sell_prob)) +
  geom_contour_filled(breaks = prob_breaks, show.legend = FALSE) +
  geom_line(data = fig7_lines,
            aes(x = price_pct, y = days, color = model, linetype = model),
            inherit.aes = FALSE, linewidth = 1.1, na.rm = TRUE) +
  geom_label(data = median_annotations,
             aes(x = price_pct, y = days, label = label),
             inherit.aes = FALSE, color = "black", fill = "white",
             size = 2.7, label.size = 0.2, nudge_y = 1.8,
             show.legend = FALSE) +
  annotate("text", x = q05 * 100, y = 29.2,
           label = sprintf("5th pct. = %.3f", q05), hjust = 0,
           size = 3, color = "grey20") +
  annotate("text", x = q95 * 100, y = 29.2,
           label = sprintf("95th pct. = %.3f", q95), hjust = 1,
           size = 3, color = "grey20") +
  scale_fill_manual(values = fill_cols) +
  scale_color_manual(values = line_cols) +
  scale_linetype_manual(values = line_types) +
  scale_x_continuous(name = "Offer price / Predicted price",
                     labels = function(x) paste0(x, "%"),
                     limits = c(q05 * 100, q95 * 100), expand = c(0, 0)) +
  scale_y_continuous(name = "Days to sell", limits = c(5, 30), expand = c(0, 0)) +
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
  "Figure 6 compares S1 and R1 Cox coefficients; TRUE suffixes are removed from term labels.",
  "Figure 7 includes S1 (evaluated at every 0.01 ratio), S3, S4, R1, and R2; only R1 and R2 medians are annotated at 100%.",
  sprintf("The displayed range edges are the 5th and 95th percentiles: %.3f and %.3f.", q05, q95)
), "robustness_data/20_redraw_figures_note.txt")
message("Saved updated Figures 5, 6, and 7 ", Sys.time())
