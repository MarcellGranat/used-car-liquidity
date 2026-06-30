source("codes/utils.R", encoding = "utf-8")

set.seed(123)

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

training_df <- df %>% 
  filter(date < "2021-07-01") 

doParallel::registerDoParallel(cores = 8)

n_grid <- 8

rec_prep  <- recipe(price ~ ., data = training_df) %>% 
  step_log(all_outcomes()) %>% 
  step_rm(id, date) %>% 
  step_normalize(all_numeric()) %>% 
  step_corr(all_numeric()) %>% 
  step_zv(all_numeric()) %>% 
  prep(retain = T)

folds <- training_df %>% 
  sample_n(1e4) %>% 
  vfold_cv(strata = price, v = 10) %>% 
  tibble() %>% 
  mutate(
    training = map(splits, training),
    testing = map(splits, testing),
    training = map(training, bake, object = rec_prep),
    testing = map(testing, bake, object = rec_prep),
  ) %>% 
  transmute(
    id,
    splits = map2(training, testing, ~ {
      make_splits(
        list(analysis   = 1:nrow(.x), 
             assessment = (nrow(.x) + 1):(nrow(.x) + nrow(.y))
        ),
        bind_rows(.x, .y)
      )
    })
  ) %>% 
  {manual_rset(.$splits, .$id)}

rec <- recipe(price ~ ., data = juice(rec_prep))

boost_rec <- recipe(price ~ ., data = juice(rec_prep)) %>% 
  step_dummy(all_nominal(), one_hot = TRUE)

wf <- workflow() %>% 
  add_recipe(rec)

boost_wf <- workflow() %>% 
  add_recipe(boost_rec)

save(
  df, folds, 
  price_change_df, 
  rec, rec_prep, boost_rec, 
  wf, boost_wf,
  training_df,
  file = "data/setup.RData"
)
