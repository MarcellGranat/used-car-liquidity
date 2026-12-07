library(tidyverse)
library(survival)

# Pools the 5 per-fold prediction files written by
# robustness/27_full_population_kfold_fold.R into a single full-population
# k-fold out-of-fold concordance for Cox and RSF, per scenario.

K <- 5L
scenarios <- c("price_diff", "offer_price", "range")

pooled_concordance <- function(duration, sold, score) {
  conc <- concordance(Surv(duration, sold) ~ score)$concordance
  max(conc, 1 - conc)
}

results <- map_dfr(scenarios, function(scenario) {
  fold_files <- sprintf("robustness_data/27_foldpreds_%s_fold%d.csv", scenario, 1:K)
  stopifnot(all(file.exists(fold_files)))
  preds <- map_dfr(fold_files, read_csv, show_col_types = FALSE)

  fold_conc_cox <- map_dbl(1:K, function(f) {
    d <- filter(preds, fold == f)
    pooled_concordance(d$duration, d$sold, d$lp_cox)
  })
  fold_conc_rsf <- map_dbl(1:K, function(f) {
    d <- filter(preds, fold == f)
    pooled_concordance(d$duration, d$sold, d$risk_rsf)
  })

  tibble(
    scenario           = scenario,
    n                  = nrow(preds),
    n_events           = sum(preds$sold),
    concordance_cv_cox = round(pooled_concordance(preds$duration, preds$sold, preds$lp_cox), 4),
    concordance_se_cox = round(sd(fold_conc_cox) / sqrt(K), 4),
    concordance_cv_rsf = round(pooled_concordance(preds$duration, preds$sold, preds$risk_rsf), 4),
    concordance_se_rsf = round(sd(fold_conc_rsf) / sqrt(K), 4)
  )
})

print(results)
write_csv(results, "robustness_data/27_full_population_kfold.csv")
message("Wrote robustness_data/27_full_population_kfold.csv")
