load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

plan(multisession, workers = 7)

c("data/boost_tree_tune.RData", "data/lm_tune.RData",
  "data/mlp_tune.RData", "data/nearest_neighbor_tune.RData",
  "data/rand_forest_tune.RData", "data/svm_tune.RData", "data/tree_tune.RData"
) %>%  
  walk(~ load(., envir = .GlobalEnv))

model_df <- tibble(model = c("lm", "tree", "boost_tree", "nearest_neighbor", "rand_forest", "mlp", "svm")) %>% 
  mutate(
    spec = map(model, ~ get(str_c(., "_spec"))),
    tuning = map(model, ~ get(str_c(., "_tune")))
  )

set.seed(1234)

folds2 <- training_df %>% 
  sample_n(10000) %>% 
  vfold_cv(strata = price, v = 10)

library(kknn)

tic("select_best_model")

cv_final <- model_df %>%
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
  crossing(folds2) %>% 
  mutate(
    training_set = map(splits, training),
    training_set = map(training_set, ~ bake(object = rec_prep, .)),
    testing_set = map(splits, testing),
    testing_set = map(testing_set, ~ bake(object = rec_prep, .)),
    fit = pmap(list(fwf, training_set, testing_set), function(x, y, z) {
      tictoc::tic(msg = x$fit$actions$model$spec$engine) # inform status
      m <- parsnip::fit(x, y)
      out <- list()
      out[[1]] <- predict(m, y)
      out[[2]] <- predict(m, z)
      tictoc::toc()
      out
    })
  )

stoc()

base_predict_folds2_df <- folds2 %>% 
  as_tibble() %>% 
  transmute(
    id,
    training_price = map(splits, ~ training(.)["price"]),
    testing_price = map(splits, ~ testing(.)["price"]),
  ) %>% 
  left_join(
    cv_final %>% 
      transmute(id, model, 
                training_set = map(fit, 1),
                testing_set = map(fit, 2)
      ) %>% 
      pivot_wider(names_from = model, values_from = c(training_set, testing_set))
  ) %>% 
  group_by(id) %>% 
  {
    training_names <- select(., starts_with("tra")) %>% 
      names() %>% 
      str_remove_all("training_|set_")
    
    training_set <- select(., starts_with("tra")) %>% 
      unnest() %>% 
      set_names(training_names) %>% 
      mutate(price = (log(price) - mean(log(training_df$price))) / sd(log(training_df$price))) %>% 
      nest() %>% 
      rename(training = data)
    
    testing_names <- select(., starts_with("te")) %>% 
      names() %>% 
      str_remove_all("testing_|set_")
    
    testing_set <- select(., starts_with("te")) %>% 
      unnest() %>% 
      set_names(testing_names) %>% 
      mutate(price = (log(price) - mean(log(training_df$price))) / sd(log(training_df$price))) %>% 
      nest() %>% 
      rename(testing = data)
    
    left_join(training_set, testing_set)
  }

super_folds2 <- base_predict_folds2_df %>%
  transmute(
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

save(folds2, base_predict_folds2_df, super_folds2, file = "data/base_predict_folds2.RData")
