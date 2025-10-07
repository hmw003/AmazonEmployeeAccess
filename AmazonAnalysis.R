library(tidyverse)
library(ggmosaic)
library(embed)
library(tidymodels)
library(vroom)

train <- vroom("train.csv")
test <- vroom("test.csv")

rFormula <- ACTION ~ .
# Action is what we are looking at with every other
#column being a predictor


my_recipe <- recipe(rFormula, data=train) %>%
  step_mutate(across(where(is.numeric), as.factor)) %>%
  step_other(all_nominal_predictors() , threshold = .001) %>%
  step_lencode_mixed( all_nominal_predictors(),outcome = vars(ACTION))

my_prep <- prep(my_recipe)
baked <- bake(my_prep, new_data = train)
