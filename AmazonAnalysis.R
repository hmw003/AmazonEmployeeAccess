# Load packages
library(tidyverse)
library(tidymodels)
library(embed)
library(vroom)

# Data -------------------------------------------------------------------
train <- vroom("train.csv")
test <- vroom("test.csv")

# Define formula
rFormula <- ACTION ~ .

# Recipe -----------------------------------------------------------------
my_recipe <- recipe(rFormula, data = train) %>%
  # Remove predictors with zero variance (important for normalization)
  step_zv(all_predictors()) %>%   # This removes any zero-variance columns
  # Optionally remove MGR_ID if it is causing issues, even if zero variance
  step_rm(MGR_ID) %>%             # Explicitly remove MGR_ID if it's still problematic
  # Convert numeric columns to factor (some Kaggle data has numeric IDs)
  step_mutate(across(where(is.numeric), as.factor)) %>%
  # Combine rare categories into "other"
  step_other(all_nominal_predictors(), threshold = 0.01) %>%
  # Target encoding (empirical Bayes encoding)
  step_lencode_mixed(all_nominal_predictors(), outcome = vars(ACTION)) %>%
  # Normalize encoded predictors (use only for numeric predictors)
  step_normalize(all_predictors())

# Model ------------------------------------------------------------------
# Logistic regression with tunable penalty and mixture
logRegModel <- logistic_reg(
  penalty = tune(),
  mixture = tune()
) %>%
  set_engine("glmnet") %>%
  set_mode("classification")

# Workflow ---------------------------------------------------------------
logReg_workflow <- workflow() %>%
  add_model(logRegModel) %>%
  add_recipe(my_recipe)

# Cross-validation -------------------------------------------------------
set.seed(123)
amazon_folds <- vfold_cv(train, v = 5, strata = ACTION)

# Grid of penalty & mixture values
lambda_grid <- grid_regular(
  penalty(range = c(-4, 0)),  # Log scale: 1e-4 to 1
  mixture(range = c(0, 1)),
  levels = 10  # Number of levels for tuning (increase to 20 if needed)
)

# Tune -------------------------------------------------------------------
set.seed(123)
tuned_results <- tune_grid(
  logReg_workflow,
  resamples = amazon_folds,
  grid = lambda_grid,
  metrics = metric_set(roc_auc),
  control = control_grid(save_pred = TRUE, verbose = TRUE)  # Add verbose for progress
)

# Find best by AUC -------------------------------------------------------
best_auc <- select_best(tuned_results, metric = "roc_auc")
best_auc

# Finalize the workflow --------------------------------------------------
final_wf <- finalize_workflow(logReg_workflow, best_auc)

# Fit on full training data ----------------------------------------------
final_fit <- final_wf %>%
  fit(data = train)

# Predictions for submission ---------------------------------------------
amazon_predictions <- predict(final_fit,
                              new_data = test,
                              type = "prob")

submission <- tibble(
  id = test$id,
  ACTION = amazon_predictions$.pred_1  # probability of ACTION == 1
)

# Save submission
write_csv(submission, "submission.csv")

print(amazon_predictions)
