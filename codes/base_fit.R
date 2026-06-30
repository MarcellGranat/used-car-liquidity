load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

c("data/boost_tree_tune.RData", "data/lm_tune.RData",
  "data/mlp_tune.RData", 
  "data/rand_forest_tune.RData", "data/svm_tune.RData", "data/tree_tune.RData"
) %>%  
  walk(~ load(., envir = .GlobalEnv))

model_df <- tibble(model = c("lm", "tree", "boost_tree",
                             "rand_forest", "mlp", "svm")) %>% 
  mutate(
    spec = map(model, ~ get(str_c(., "_spec"))),
    tuning = map(model, ~ get(str_c(., "_tune")))
  )

set.seed(1234)

tic("base_fit")

base_predict_df <- model_df %>%
  mutate(
    model_rec = map(model, ~ {
      if (. == "boost_tree") {
        boost_rec
      } else {
        rec
      }
    }),
    wf = map(model_rec, ~ add_recipe(workflow(), .)),
    fwf = map2(wf, spec, ~ add_model(.x, .y)),
    fwf = map2(fwf, tuning, ~ finalize_workflow(.x, select_best(.y, "rsq")))
  ) %>% 
  crossing(tibble(training_set = list(juice(rec_prep)), testing_set = list(bake(rec_prep, df)))) %>% 
  mutate(
    .pred = pmap(list(fwf, training_set, testing_set), function(x, y, z) {
      tictoc::tic(msg = x$fit$actions$model$spec$engine) # inform status
      m <- parsnip::fit(x, y)
      out <- predict(m, z)
      tictoc::toc()
      out
    })
  ) %>% 
  select(model, .pred)
  
stoc()

save(base_predict_df, file = "data/base_predict.RData")