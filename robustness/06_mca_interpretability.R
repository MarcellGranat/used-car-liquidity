library(tidyverse)
library(ggrepel)

N_DIMS <- 5
N_TOP <- 10
N_BIPLOT_DIM1 <- 6
N_BIPLOT_DIM2 <- 10
BIPLOT_POINT_SIZE <- 1.4
BIPLOT_RED <- "#c72534"

ACCESSORY_LABELS <- c(
  abs_blokkolasgatlo = "ABS",
  allithato_kormany = "adjustable steering wheel",
  automatikusan_sotetedo_belso_tukor = "automatically dimming interior mirror",
  automatikusan_sotetedo_kulso_tukor = "automatically dimming exterior mirror",
  centralzar = "central locking",
  elektromos_ablak_elol = "front electric windows",
  elektromosan_behajthato_kulso_tukrok = "folding exterior mirrors",
  elso_hatso_parkoloradar = "front and rear parking radar",
  kanyarkoveto_fenyszoro = "cornering headlights",
  kulcsnelkuli_inditas = "keyless start",
  oldallegzsak = "side airbag",
  rendszeresen_karbantartott = "regularly maintained",
  savtarto_rendszer = "lane keeping system",
  szervokormany = "power steering",
  tabla_felismero_funkcio = "traffic sign recognition",
  tavolsagtarto_tempomat = "adaptive cruise control",
  tolatokamera = "reversing camera",
  ulesmagassag_allitas = "seat height adjustment",
  utasoldali_legzsak = "passenger airbag",
  vezetooldali_legzsak = "driver airbag"
)

format_axis <- function(x) {
  if_else(abs(x) < .Machine$double.eps, "0", scales::label_scientific()(x))
}

format_category_label <- function(variable, level) {
  variable_label <- recode(variable, !!!ACCESSORY_LABELS, .default = str_replace_all(variable, "_", " "))
  level_label <- case_when(
    level == "TRUE" ~ "present",
    level == "FALSE" ~ "absent",
    TRUE ~ level
  )

  str_glue("{variable_label} ({level_label})")
}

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

biplot_categories <- bind_rows(
  contribution_long_df %>%
    filter(dimension == 1) %>%
    slice_max(contribution_pct, n = N_BIPLOT_DIM1),
  contribution_long_df %>%
    filter(dimension == 2) %>%
    slice_max(contribution_pct, n = N_BIPLOT_DIM2)
) %>%
  distinct(category)

biplot_df <- as_tibble(cs[, 1:2], rownames = "category") %>%
  rename(dim1 = `1`, dim2 = `2`) %>%
  inner_join(biplot_categories, by = "category") %>%
  left_join(select(mass_df, category, variable, level), by = "category") %>%
  mutate(label = format_category_label(variable, level))

x_limit <- max(abs(biplot_df$dim1)) * 1.18
y_limit <- max(biplot_df$dim2) * 1.18
dim1_pct <- eigen_df %>% filter(dimension == 1) %>% pull(pct_of_retained_variance) %>% round(1)
dim2_pct <- eigen_df %>% filter(dimension == 2) %>% pull(pct_of_retained_variance) %>% round(1)

mca_biplot <- ggplot(biplot_df, aes(x = dim1, y = dim2)) +
  geom_hline(yintercept = 0, colour = "grey55", linewidth = 0.35) +
  geom_vline(xintercept = 0, colour = "grey55", linewidth = 0.35) +
  geom_point(colour = BIPLOT_RED, fill = BIPLOT_RED, size = BIPLOT_POINT_SIZE, alpha = 0.9) +
  geom_label_repel(
    aes(label = label),
    colour = BIPLOT_RED,
    fill = "white",
    label.size = 0.18,
    size = 3.2,
    min.segment.length = 0,
    box.padding = 0.18,
    point.padding = 0.08,
    segment.colour = BIPLOT_RED,
    seed = 20260729
  ) +
  scale_x_continuous(
    limits = c(-x_limit, x_limit),
    labels = format_axis
  ) +
  scale_y_continuous(
    limits = c(0, y_limit),
    labels = format_axis
  ) +
  labs(
    title = "MCA biplot for vehicle accessory categories",
    subtitle = "Top contributing category levels for dimensions 1 and 2",
    x = str_glue("Dimension 1 ({dim1_pct}% of MCA inertia)"),
    y = str_glue("Dimension 2 ({dim2_pct}% of MCA inertia)")
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 15),
    plot.subtitle = element_text(size = 11),
    axis.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    plot.margin = margin(8, 18, 8, 8)
  )

ggsave("robustness_data/06_mca_biplot.pdf", mca_biplot, width = 8.2, height = 5.6)
ggsave("robustness_data/06_mca_biplot.png", mca_biplot, width = 8.2, height = 5.6, dpi = 300)
