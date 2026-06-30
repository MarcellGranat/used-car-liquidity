load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

set.seed(123)


n_grid <- 128

tic("boost_tree_tune")

boost_tree_spec <- boost_tree(tree_depth = tune(), trees = tune(), learn_rate = tune(),
             min_n = tune(), loss_reduction = tune(), sample_size = tune(),
             stop_iter = tune()) %>%
  set_engine('xgboost') %>%
  set_mode('regression')

boost_tree_tune <- tune_grid(
  add_model(boost_wf, boost_tree_spec), 
  resamples = folds,
  grid = n_grid
)

stoc() 

save(boost_tree_spec, boost_tree_tune, file = "data/boost_tree_tune.RData")