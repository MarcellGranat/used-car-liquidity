load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

set.seed(123)

n_grid <- 32

tic("rand_forest")

rand_forest_spec <-
  rand_forest(mtry = tune(), min_n = tune()) %>%
  set_engine('randomForest') %>%
  set_mode('regression')

rand_forest_tune <- tune_grid(
  add_model(wf, rand_forest_spec), 
  resamples = folds,
  grid = n_grid
)

stoc()

save(list = c("rand_forest_spec", "rand_forest_tune"), file = "data/rand_forest_tune.RData")