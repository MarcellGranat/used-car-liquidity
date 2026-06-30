load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

tic("lm_tune")

load("data/base_predict.RData")

library(kknn)

load("data/tuning_l.RData")

c("data/boost_tree_tune.RData", "data/lm_tune.RData",
  "data/mlp_tune.RData", "data/nearest_neighbor_tune.RData",
  "data/rand_forest_tune.RData", "data/svm_tune.RData", "data/tree_tune.RData"
) %>% 
  walk(~ load(., envir = .GlobalEnv))

base_predict_unnested_df <- base_predict_df %>% 
  pivot_wider(names_from = model, values_from = .pred) %>% 
  {set_names(unnest(.), names(.))} %>% 
  bind_cols(
    select(df, date), # date for splitting to training
    select(bake(rec_prep, df), price) # price after log and scale
    )

base_predict_training_set <- base_predict_unnested_df %>% 
  filter(date < "2021-07-01") %>% 
  select(- date)

base_predict_testing_set <- base_predict_unnested_df %>% 
  select(- date)

tic("super_fit")

super_predict_df <- tibble(model = c("lm", "tree", "boost_tree", "nearest_neighbor",
                                     "rand_forest", "mlp", "svm")) %>% 
  mutate(
    spec = map(model, ~ get(str_c(., "_spec"))),
    tuning = tuning_l, # output from super_tuning.R
    wf = list(add_recipe(workflow(), recipe(price ~ ., data = base_predict_training_set))),
    fwf = map2(wf, spec, ~ add_model(.x, .y)),
    fwf = map2(fwf, tuning, ~ finalize_workflow(.x, select_best(.y, "rsq")))
  ) %>% 
  transmute(
    model, 
    .pred = map(fwf, ~ {
      tictoc::tic(msg = .$fit$actions$model$spec$engine) # inform status
      m <- parsnip::fit(., base_predict_training_set)
      out <- predict(m, base_predict_testing_set)
      tictoc::toc()
      out
    })
  )

stoc("super_fit")

save(super_predict_df, file = "data/super_predict_df.RData")
