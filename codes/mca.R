library(MASS)
source("codes/utils.R") # restart after running << masked funs

load("data/cars_data.RData")

tic("mca")

additional_factor_df <- cars_data %>%
  dplyr::select(id, where(is.factor)) %>%
  dplyr::select(id, where(~ n_distinct(.) >= 10))

omit_cars <- additional_factor_df %>% 
  pivot_longer(-1) %>% 
  group_by(name, value) %>% 
  filter(n() <= 10) %>% 
  ungroup()

factor_df <- accessories_df %>% 
  dplyr::select(id, where(~ is.logical(.) && n_distinct(.) != 0)) %>% 
  left_join(additional_factor_df) %>%
  mutate_at(-1, as.factor) %>% 
  na.omit()

training_df <- factor_df %>% 
  group_by_at(setdiff(names(additional_factor_df), "id")) %>%
  sample_frac(., size=.05) %>%
  ungroup() %>%
  na.omit() %>% 
  dplyr::select(where(~ n_distinct(.) > 1), -id) %>% 
  mutate_all(as.character) %>% 
  mutate_all(as.factor)

n_factor <- training_df %>%
  # ncp must cover the full eigenvalue spectrum -- FactoMineR::MCA()'s default
  # ncp=5 silently truncates get_eigenvalue() to 5 rows, which collapses the
  # eigenvalue > mean(eigenvalue) rule to a near-meaningless cutoff.
  FactoMineR::MCA(graph = FALSE, ncp = sum(map_int(training_df, nlevels)) - ncol(training_df)) %>% # can calculate n_factor only from {FactoMineR}
  factoextra::get_eigenvalue() %>%
  data.frame() %>%
  filter(eigenvalue > mean(eigenvalue)) %>%
  nrow()

fit_mca <- training_df %>% 
  MASS::mca(nf = n_factor) # can predict only w {MASS}

mca_factor_df <- factor_df %>% 
  dplyr::select(names(training_df)) %>% 
  mutate_all(as.character) %>% 
  mutate_all(as.factor) %>% 
  group_by(cut(row_number(), 100)) %>% # split the df to 100 pieces to avoid memory overload
  group_map(~.) %>% 
  map(~ data.frame(predict(object = fit_mca, newdata = .))) %>% # predict values parallel
  bind_rows() %>% 
  rename_all(~ str_c("fct_", str_remove_all(., "\\D"))) %>% 
  bind_cols(factor_df["id"]) %>% 
  left_join(x = cars_data["id"]) # same row order as the original data

stoc()

save(list = c("mca_factor_df", "fit_mca"), file = "data/mca.RData")
