library(tidyverse)

N_DIMS <- 5
N_TOP <- 10

load("data/mca.RData") # fit_mca, mca_factor_df
load("data/cars_data.RData") # cars_data, accessories_df

# Rebuild the same category set MCA was fit on (codes/mca.R's factor_df),
# to get population-level category frequencies ("mass") for the
# contribution calculation. fit_mca itself was fit on a 5% stratified
# subsample (training_df in codes/mca.R, unseeded), so using the full
# population's frequencies here is an approximation -- documented below.
additional_factor_df <- cars_data %>%
  select(id, where(is.factor)) %>%
  select(id, where(~ n_distinct(.) >= 10))

factor_df <- accessories_df %>%
  select(id, where(~ is.logical(.) && n_distinct(.) != 0)) %>%
  left_join(additional_factor_df, by = "id") %>%
  mutate(across(-id, as.factor)) %>%
  na.omit()

cs <- fit_mca$cs # category coordinates: category x dimension
n_factor <- ncol(cs)
N_DIMS <- min(N_DIMS, n_factor)

category_levels <- rownames(cs)
mass_df <- map_dfr(setdiff(names(factor_df), "id"), function(v) {
  tab <- table(factor_df[[v]])
  tibble(
    category = str_c(v, ".", names(tab)),
    variable = v,
    level = names(tab),
    mass = as.numeric(tab) / nrow(factor_df)
  )
})
mass_df <- mass_df %>% filter(category %in% category_levels)

eigen_df <- tibble(dimension = seq_len(n_factor), eigenvalue = fit_mca$d^2) %>%
  mutate(pct_of_retained_variance = 100 * eigenvalue / sum(eigenvalue))

contribution_long_df <- as_tibble(cs, rownames = "category") %>%
  pivot_longer(-category, names_to = "dimension", values_to = "coord") %>%
  mutate(dimension = as.integer(dimension)) %>%
  left_join(mass_df, by = "category") %>%
  filter(!is.na(mass)) %>%
  group_by(dimension) %>%
  mutate(
    raw_ctr = mass * coord^2,
    contribution_pct = 100 * raw_ctr / sum(raw_ctr)
  ) %>%
  ungroup()

top_loadings_df <- contribution_long_df %>%
  filter(dimension <= N_DIMS) %>%
  group_by(dimension) %>%
  slice_max(contribution_pct, n = N_TOP) %>%
  left_join(select(eigen_df, dimension, pct_of_retained_variance), by = "dimension") %>%
  transmute(
    dimension, variable, level, coord = round(coord, 4),
    contribution_pct = round(contribution_pct, 2),
    dim_pct_of_retained_variance = round(pct_of_retained_variance, 2)
  ) %>%
  arrange(dimension, desc(contribution_pct))

print(top_loadings_df, n = 50)

dir.create("robustness_data", showWarnings = FALSE)
write_csv(top_loadings_df, "robustness_data/06_mca_top_loadings.csv")

latex_lines <- top_loadings_df %>%
  group_by(dimension) %>%
  group_map(~ {
    c(
      str_glue("\\multicolumn{{4}}{{l}}{{\\textbf{{Dimension {.y$dimension} ({unique(.x$dim_pct_of_retained_variance)}\\% of retained variance)}}}} \\\\"),
      str_glue("{.x$variable} & {.x$level} & {.x$coord} & {.x$contribution_pct}\\% \\\\")
    )
  }) %>%
  unlist()

latex_table <- c(
  "\\begin{tabular}{l l c c}",
  "\\hline",
  "Variable & Level & Coordinate & Contribution \\\\",
  "\\hline",
  latex_lines,
  "\\hline",
  "\\end{tabular}"
)
write_lines(latex_table, "robustness_data/06_mca_top_loadings.tex")

write_lines(
  c(
    "MCA interpretability appendix -- diagnostic note",
    "=================================================",
    str_glue("fit_mca retains {n_factor} dimensions (eigenvalue > mean rule, full spectrum -- see codes/mca.R fix)."),
    "Category masses (frequencies) are computed on the full cleaned population (data/cars_data.RData),",
    "not on the exact 5% stratified subsample MCA was fit on (codes/mca.R's training_df is unseeded and",
    "not persisted), so contribution percentages are an approximation of the standard MCA contribution",
    "statistic. This is an appendix/diagnostic table only -- it does not replace or alter the MCA step",
    "used in the main pipeline."
  ),
  "robustness_data/06_mca_note.txt"
)
