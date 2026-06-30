load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

set.seed(123)

n_grid <- 128

tic("svm_tune")

svm_spec <- svm_rbf(cost = tune(), rbf_sigma = tune(), margin = tune()) %>%
  set_engine('kernlab') %>%
  set_mode('regression')

svm_tune <- tune_grid(
  add_model(wf, svm_spec), 
  resamples = folds,
  grid = n_grid
)

stoc()

save(svm_spec, svm_tune, file = "data/svm_tune.RData")