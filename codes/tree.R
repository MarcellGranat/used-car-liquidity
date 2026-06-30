load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

set.seed(123)

tic("tree_tune")

n_grid <- 64

tic("tree_tune")

tree_spec <- decision_tree(tree_depth = tune(), 
                           min_n = tune(), 
                           cost_complexity = tune()) %>%
  set_engine('rpart') %>%
  set_mode('regression')

tree_tune <- tune_grid(
  add_model(wf, tree_spec), 
  resamples = folds,
  grid = n_grid
)

stoc()

save(list = c("tree_spec", "tree_tune"), file = "data/tree_tune.RData")