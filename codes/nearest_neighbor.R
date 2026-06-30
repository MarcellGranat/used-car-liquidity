load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

set.seed(123)

n_grid <- 32

tic("nearest_neighbor_tune")

nearest_neighbor_spec <-
  nearest_neighbor(neighbors = tune(), weight_func = tune(), dist_power = tune()) %>%
  set_engine('kknn') %>%
  set_mode('regression')

nearest_neighbor_tune <- tune_grid(
  add_model(wf, nearest_neighbor_spec), 
  resamples = folds,
  grid = n_grid
)

stoc()

save(nearest_neighbor_spec, nearest_neighbor_tune,
     file = "data/nearest_neighbor_tune.RData")