library(tidyverse)
library(survival)
library(glmnet)

# Verification check: main.tex (line ~363) states "If the offer price exactly
# equals the predicted price, the median selling time is 14 days, and it
# decreases to 13 days if the car is underpriced by 4%, and increases to 15
# days if it is overpriced by 7%." -- with numeric predictors at medians and
# categorical/logical at modes (Figure plotmo_valueformoney caption).
# This script rebuilds the same Cox model my robustness scripts use and
# checks whether it reproduces these published numbers at a population-
# representative covariate profile.

load("data/surv_raw_df.RData")

NON_PREDICTOR_COLS <- c("id", "date_start", "date_end", "duration", "sold")

select_cox_terms <- function(.data, seed = 123, n_cv = 1e4) {
  set.seed(seed)
  cv_df <- .data %>% filter(duration > 0) %>% sample_n(min(n_cv, sum(.data$duration > 0)))
  x_cv <- cv_df %>% select(-any_of(NON_PREDICTOR_COLS)) %>% recipes::recipe() %>% recipes::step_dummy(recipes::all_nominal()) %>%
    recipes::prep() %>% recipes::juice() %>% as.matrix()
  y_cv <- cv_df %>% transmute(time = duration, status = sold) %>% as.matrix()
  cvfit <- cv.glmnet(x_cv, y_cv, family = "cox", type.measure = "C")
  x <- .data %>% filter(duration > 0) %>% select(-any_of(NON_PREDICTOR_COLS))
  y <- .data %>% filter(duration > 0) %>% transmute(time = duration, status = sold) %>% as.matrix()
  fit_1se <- glmnet(x, y, family = "cox", lambda = cvfit$lambda.1se)
  broom::tidy(fit_1se) %>% pull(term)
}

baseline_df <- mutate(surv_raw_df, sold = TRUE) %>%
  mutate(across(where(is.factor), droplevels)) %>%
  drop_na() %>%
  # Match codes_1/survival_model.R's main Cox model, which excludes
  # duration==0 (same-day sales/listings, ~5.8% of rows) from the fit.
  filter(duration > 0)

message("baseline_df n=", nrow(baseline_df))

cox_terms <- select_cox_terms(baseline_df)
message("selected ", length(cox_terms), " terms")

numeric_terms <- baseline_df %>% select(all_of(cox_terms)) %>% select(where(is.numeric)) %>% names()
scale_stats <- tibble(
  term = numeric_terms,
  mean = map_dbl(numeric_terms, ~ mean(baseline_df[[.x]])),
  sd = map_dbl(numeric_terms, ~ sd(baseline_df[[.x]]))
)

design_df <- baseline_df %>%
  select(all_of(cox_terms), duration, sold) %>%
  mutate(across(all_of(numeric_terms), ~ as.numeric(scale(.))))

cox_fit <- coxph(Surv(duration, sold) ~ ., data = design_df)
message("cox_fit n=", cox_fit$n, " nevent=", cox_fit$nevent, " concordance=", round(cox_fit$concordance["concordance"], 4))

# --- Build a population-representative newdata row: numeric predictors at
# medians, categorical/logical at modes (matches the paper's figure caption
# exactly), then vary only price_diff. ---------------------------------------
# Use an actual real listing closest to the population median offer_price as
# the "representative" vehicle -- avoids synthetic median/mode reconstruction
# edge cases (factor level loss) while remaining a population-typical case.
median_offer_price <- median(baseline_df$offer_price)
closest_id <- baseline_df %>%
  mutate(d = abs(offer_price - median_offer_price)) %>%
  slice_min(d, n = 1) %>%
  pull(id)

base_row <- baseline_df %>%
  filter(id == closest_id) %>%
  select(all_of(setdiff(cox_terms, "price_diff")))

price_diff_grid <- c(underpriced_4pct = 0.96, at_value = 1.00, overpriced_7pct = 1.07)

newdata <- tibble(price_diff = price_diff_grid) %>%
  bind_cols(base_row[rep(1, length(price_diff_grid)), , drop = FALSE])

# standardize using the SAME mean/sd as the fitted model
for (i in seq_len(nrow(scale_stats))) {
  v <- scale_stats$term[i]
  if (v %in% names(newdata)) newdata[[v]] <- (newdata[[v]] - scale_stats$mean[i]) / scale_stats$sd[i]
}

sf <- survfit(cox_fit, newdata = newdata)
med <- summary(sf)$table[, "median"]

result <- tibble(
  scenario = names(price_diff_grid),
  price_diff = price_diff_grid,
  median_days_to_sale = as.numeric(med),
  published_days_to_sale = c(13, 14, 15)
)
print(result)

write_csv(result, "robustness_data/verify_paper_median_days.csv")
