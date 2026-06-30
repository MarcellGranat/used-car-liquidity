# same code as super tuning, but without kknn predictor
# < significant worse predictability? >

load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

load("data/base_predict_folds2.RData")

super_folds2 <- super_folds2 %>% # removing nearest_neighbor
  mutate(
    training = map(splits, training),
    testing = map(splits, testing),
    training = map(training, select, - nearest_neighbor),
    testing = map(testing, select, - nearest_neighbor), # ^  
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

wf_df <- model_df %>% 
  transmute(
    model,
    wf = map(spec, function(x) {
      workflow() %>% 
        add_recipe(recipe(price ~ ., data = super_folds2$splits[[1]])) %>% 
        add_model(x)  
    }),
    n_grid = map_dbl(model_df$tuning, ~ nrow(pull(., .metrics)[[1]]) / 2)
  )

tuning_l_wo_kknn <- list()

doParallel::registerDoParallel(cores = 8)

tic("super_tuning_wo_knnn")

for (i in 1:nrow(wf_df)) {
  message(wf_df[[1]][[i]])
  
  w <- wf_df[[2]][[i]] 
  
  tuning_l_wo_kknn[[i]] <- tune_grid(
    w, 
    resamples = super_folds2,
    grid = wf_df[[3]][[i]] 
  )
}

stoc()

save(tuning_l_wo_kknn, file = "data/tuning_l_wo_kknn.RData")
