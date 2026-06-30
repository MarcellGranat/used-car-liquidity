library(tidyverse)
library(tidymodels)

load("data/boost_tree_tune.RData")
load("data/setup.RData")

wf <- boost_wf %>%
  add_model(boost_tree_spec) %>% 
  finalize_workflow(select_best(boost_tree_tune))


load("data/cars_data_imputed.RData")
load("data/mca.RData")

combined_df <- last_price_df %>% 
  select(id, date = end, price) %>% 
  arrange(desc(date)) %>%
  filter(!duplicated(id)) %>% # last observed price by car
  left_join(
    select(cars_data_imputed, id, where(~ is.numeric(.) | n_distinct(.) < 10)) # variables not in MCA
  ) %>%
  filter(!is.na(kilometerora_allasa) & !is.na(price)) %>% # probably just add
  left_join(mca_factor_df) # variables from MCA

price_change_df <- prices_df %>% 
  group_by(id) %>% 
  summarise(
    min_price = min(price, na.rm = TRUE),
    max_price = max(price, na.rm = TRUE),
    price_change = max_price / min_price
  )

df <- combined_df %>% 
  anti_join(
    price_change_df %>% 
      filter(price_change > 5) %>% # unrealistic jump in price ~ 100 cars
      select(id)
  ) %>% 
  filter(price <= 3e7 & price >= 3e5 & !is.na(fct_1)) %>%  # unrealistic prices ~ 15 000 cars
  na.omit() %>% 
  filter(allapot != "Other") # occured only 4 times, but 0 before 2021-07-01 >> error in prediction

fitted_values_df <- df %>%
  arrange(date) %>%
  mutate(m = row_number() %/% 9000 + 1) %>%
  group_by(m) %>%
  # name-based (not positional) nesting -- group_by(m) reorders columns in
  # current dplyr, which broke the original nest(id = 1:2, data = 3:fct_80)
  nest(id = c(id, date), data = -c(id, date, m)) %>%
  mutate(
    # recipes::bake() now requires step_rm(id, date)'s input columns to be
    # present in new_data even though the step itself drops them, so they
    # must be re-attached here before baking (newer `recipes` than this
    # 2022 script was written against).
    baked = map2(id, data, ~ bake(object = rec_prep, bind_cols(.x, .y))),
    fit = map2(baked, m, ~ {
      message("rolling-window chunk ", .y)
      model <- parsnip::fit(object = wf, .x)
      predict(model, new_data = .x)
    })
  )

# predict unsolds with the last model

load("data/unsold_cars.RData")
load("data/mca.RData")
load("data/mca_unsold_df")

combined_unsold_df <- last_prices_unsold_df %>% 
  select(id, date = end, price) %>% 
  arrange(desc(date)) %>%
  filter(!duplicated(id)) %>% # last observed price by car
  left_join(
    select(cars_unsold_df, id, where(~ is.numeric(.) | n_distinct(.) < 10)) # variables not in MCA
  ) %>%
  filter(!is.na(kilometerora_allasa) & !is.na(price)) %>% # probably just add
  left_join(mca_unsold_df) # variables from MCA

price_unsold_change_df <- prices_unsold_df %>% 
  group_by(id) %>% 
  summarise(
    min_price = min(price, na.rm = TRUE),
    max_price = max(price, na.rm = TRUE),
    price_change = max_price / min_price
  )

unsold_df <- combined_unsold_df %>% 
  anti_join(
    price_unsold_change_df %>% 
      filter(price_change > 5) %>% # unrealistic jump in price ~ 100 cars
      select(id)
  ) %>% 
  filter(price <= 3e7 & price >= 3e5 & !is.na(fct_1)) %>%  # unrealistic prices ~ 15 000 cars
  na.omit() %>% 
  filter(allapot != "Other") # occured only 4 times, but 0 before 2021-07-01 >> error in prediction

last_model <- fitted_values_df %>% 
  pull(baked) %>% 
  last() %>% 
  parsnip::fit(object = wf, .)

unsold_fitted_values_df <- unsold_df %>% 
  mutate(m = max(fitted_values_df$m) + 1) %>% 
  group_by(m) %>% 
  # name-based (not positional) nesting -- group_by(m) reorders columns in
  # current dplyr, which broke the original nest(id = 1:2, data = 3:fct_80)
  nest(id = c(id, date), data = -c(id, date, m)) %>%
  mutate(
    baked = map2(id, data, ~ bake(object = rec_prep, bind_cols(.x, .y))),
    fit = map(baked, ~ predict(last_model, new_data = .))
  )

fair_prices_df <- fitted_values_df %>% 
  bind_rows(unsold_fitted_values_df)

save(fair_prices_df, file = "data/fair_prices_df.RData")
