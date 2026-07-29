library(tidyverse)
library(survival)
library(glmnet)
library(ranger)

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


overlap_check <- coef_plot_df %>% 
  dplyr::select(term, model, estimate, conf.low, conf.high) %>%
  tidyr::pivot_wider(names_from = model, values_from = c(estimate, conf.low, conf.high))

coef_s1_wide <- coef_plot_df %>% dplyr::filter(model == 'Cox (S1)') %>% dplyr::select(term, est_s1=estimate, low_s1=conf.low, high_s1=conf.high)
coef_r1_wide <- coef_plot_df %>% dplyr::filter(model == 'Cox / Inter-ventile (R1)') %>% dplyr::select(term, est_r1=estimate, low_r1=conf.low, high_r1=conf.high)

joined <- dplyr::inner_join(coef_s1_wide, coef_r1_wide, by='term')
non_overlap <- joined %>% dplyr::filter(high_s1 < low_r1 | high_r1 < low_s1)

print('Non-overlapping terms:')
print(non_overlap)
