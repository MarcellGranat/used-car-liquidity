load("data/setup.RData")
source("codes/utils.R", encoding = "utf-8")

set.seed(123)

tic("lm_tune")

lm_spec <- linear_reg() %>%
  set_engine('lm')

lm_tune <- tune_grid(
  add_model(wf, lm_spec), 
  resamples = folds,
  grid = 1
)

stoc()

save(list = c("lm_spec", "lm_tune"), file = "data/lm_tune.RData")
