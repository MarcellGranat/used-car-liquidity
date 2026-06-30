library(tidyverse)
library(MASS) # required for predict.mca S3 dispatch

# data/mca_unsold_df was built against an earlier fit_mca (80 factors).
# codes/mca.R has since been re-run with the eigenvalue>mean fix and now
# yields 82 factors (see codes/mca.R), so the old mca_unsold_df is
# incompatible with the current data/mca.RData / data/setup.RData and
# breaks codes/predict_price.R's "predict unsolds" step. This rebuilds it,
# mirroring codes_1/unsold_mca.R's logic (fixing its aux_mca/aux_mca_lvl_df
# naming bug) against the current fit_mca.

load("data/unsold_cars.RData") # cars_unsold_df, accessories_unsold_df, ...
load("data/mca.RData") # fit_mca, mca_factor_df

category_levels <- rownames(fit_mca$cs)
fit_vars <- unique(sub("\\.[^.]+$", "", category_levels))

additional_factor_df <- cars_unsold_df %>%
  dplyr::select(id, where(is.factor)) %>%
  dplyr::select(id, where(~ n_distinct(.) >= 10))

factor_df <- accessories_unsold_df %>%
  dplyr::select(id, where(~ is.logical(.) && n_distinct(.) != 0)) %>%
  left_join(additional_factor_df, by = "id") %>%
  mutate(across(-id, as.factor)) %>%
  na.omit() %>%
  dplyr::select(id, any_of(fit_vars))

stopifnot(setequal(setdiff(names(factor_df), "id"), fit_vars))

level_lookup <- split(
  sub("^[^.]+\\.", "", category_levels),
  sub("\\.[^.]+$", "", category_levels)
)

factor_df_aligned <- factor_df %>%
  mutate(across(
    all_of(fit_vars),
    ~ factor(as.character(.x), levels = level_lookup[[cur_column()]])
  )) %>%
  na.omit()

cat("Rows before level alignment:", nrow(factor_df), " after:", nrow(factor_df_aligned), "\n")

mca_unsold_df <- factor_df_aligned %>%
  dplyr::select(-id) %>%
  group_by(cut(row_number(), 20)) %>%
  group_map(~.) %>%
  map(~ data.frame(predict(object = fit_mca, newdata = .))) %>%
  bind_rows() %>%
  rename_all(~ str_c("fct_", str_remove_all(., "\\D"))) %>%
  bind_cols(factor_df_aligned["id"]) %>%
  dplyr::select(id, everything()) %>%
  left_join(x = cars_unsold_df["id"]) # keep same row order/coverage as cars_unsold_df

cat("mca_unsold_df dim:", dim(mca_unsold_df), "\n")
save(mca_unsold_df, file = "data/mca_unsold_df")
