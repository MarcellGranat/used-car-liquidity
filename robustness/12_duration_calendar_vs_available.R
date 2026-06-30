library(tidyverse)
library(survival)
library(glmnet)

# CONTEXT.md robustness extension: does the definition of "time-to-sale"
# affect the Cox model?
#
# The main pipeline uses calendar duration = date_end - date_start. An
# alternative is "available duration" = number of days the listing actually
# appeared in the daily scrape (n_obs from 00_id_summary.rds). For cars with
# repost gaps, available_duration < calendar_duration. This check refits the
# published Cox model under both definitions and compares price_diff HR and
# concordance.

message("Loading data ", Sys.time())
load("data/surv_raw_df.RData")         # surv_raw_df
id_summary <- readRDS("robustness_data/00_id_summary.rds")  # n_obs per id
message("Data loaded ", Sys.time())

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, nrow(.)))
  x_cv <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>%
    recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv <- cv_df %>% transmute(time = duration, status = sold) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = sold) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

fit_cox_scenario <- function(.data, label) {
  message("  Selecting terms for: ", label)
  terms <- select_cox_terms(.data)
  message("  n_terms=", length(terms))
  numeric_terms <- .data %>% select(all_of(terms)) %>% select(where(is.numeric)) %>% names()
  design_df <- .data %>%
    select(all_of(terms), duration, sold) %>%
    mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))
  fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
  hr_row <- broom::tidy(fit, conf.int = TRUE, exponentiate = TRUE) %>%
    filter(term == "price_diff")
  tibble(
    scenario     = label,
    n            = fit$n,
    n_events     = fit$nevent,
    n_terms      = length(terms),
    concordance  = round(fit$concordance["concordance"], 4),
    hr_price_diff = if (nrow(hr_row) == 1) hr_row$estimate else NA_real_,
    hr_conf_low   = if (nrow(hr_row) == 1) hr_row$conf.low else NA_real_,
    hr_conf_high  = if (nrow(hr_row) == 1) hr_row$conf.high else NA_real_,
    hr_pvalue     = if (nrow(hr_row) == 1) hr_row$p.value else NA_real_
  )
}

# --- Scenario A: calendar duration (published approach) ---------------------
baseline_df <- mutate(surv_raw_df, sold = TRUE) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na()
message("Scenario A (calendar): n=", nrow(baseline_df))

# --- Scenario B: available duration (count of scrape days present) ----------
available_df <- baseline_df %>%
  left_join(id_summary %>% select(id, n_obs), by = "id") %>%
  filter(!is.na(n_obs), n_obs > 0) %>%
  mutate(duration = n_obs) %>%         # replace calendar duration with scrape-day count
  select(-n_obs)
message("Scenario B (available): n=", nrow(available_df))

cat("\nDifference between calendar and available duration:\n")
diff_df <- baseline_df %>%
  left_join(id_summary %>% select(id, n_obs), by = "id") %>%
  filter(!is.na(n_obs)) %>%
  transmute(
    calendar_duration  = duration,
    available_duration = n_obs,
    diff               = duration - n_obs
  )
print(summary(diff_df$diff))
cat("Cars with gap > 7 days:", sum(diff_df$diff > 7, na.rm = TRUE), "\n")

message("Fitting Cox models...")
result_a <- fit_cox_scenario(baseline_df, "calendar duration (date_end - date_start)")
result_b <- fit_cox_scenario(available_df, "available duration (n_obs scrape days)")

comparison_df <- bind_rows(result_a, result_b)
print(comparison_df)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(comparison_df, "robustness_data/12_duration_definition_comparison.csv")

write_lines(
  c(
    "Duration definition robustness -- note",
    "========================================",
    "Calendar duration: as.numeric(date_end - date_start) -- the published approach.",
    "  This equals the total calendar span from first to last observed listing date.",
    "Available duration: n_obs -- the count of daily scrape snapshots in which the",
    "  listing appeared. For cars with repost gaps, n_obs < calendar_duration.",
    "  For continuously-listed cars, n_obs ≈ calendar_duration (scraper runs daily).",
    "",
    "Both scenarios use the same LASSO term selection, sold=TRUE for all,",
    "and numeric covariate standardization. Cox model is unregularized coxph()",
    "re-fit on the LASSO-selected terms (same as published pipeline).",
    "",
    "Interpretation: if HR and concordance are stable across the two duration",
    "definitions, the main findings are robust to how listing exposure time is",
    "measured."
  ),
  "robustness_data/12_duration_definition_note.txt"
)

message("Done ", Sys.time())
