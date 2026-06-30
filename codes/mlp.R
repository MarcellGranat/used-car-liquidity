load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

set.seed(123)

n_grid <- 64

tic("mlp_tune")

mlp_spec <-
  mlp(hidden_units = tune(), penalty = tune(), epochs = tune()) %>%
  set_engine('nnet') %>%
  set_mode('regression')

mlp_tune <- tune_grid(
  add_model(wf, mlp_spec), 
  resamples = folds,
  grid = n_grid
)

stoc()

save(mlp_spec, mlp_tune, file = "data/mlp_tune.RData")


