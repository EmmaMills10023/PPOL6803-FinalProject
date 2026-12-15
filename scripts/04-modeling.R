# Final Project
# 04 - Modeling: predict upazila poverty with lasso, KNN and a regression tree
#

#
# these are the packages to install once if you don't have them! 
#   install.packages(c("tidymodels", "glmnet", "kknn", "rpart"))

#  0. Packages
library(tidyverse)
library(tidymodels)

set.seed(670)  


# 1. Read the clean data and add a rural/urban label
upazilas <- read_csv("data/processed/upazila_clean.csv") |>
  mutate(rural = if_else(rural_pop_pct > 50, "rural", "urban"))

count(upazilas, rural)   # 475 rural (88%), 69 urban (12%)


# 2. Split into training and test sets
# Training set (80%): the models learn from this 
# Test set (20%): we hide it until the very end, to get an honest score.
# strata = rural makes sure both sets have the same rural/urban mix, so the test set has enough urban upazilas to compare errors later.
upz_split <- initial_split(upazilas, prop = 0.8, strata = rural)
upz_train <- training(upz_split)
upz_test  <- testing(upz_split)


# Cross-validation folds (only on the training set) 
# 5-fold CV: cut the training set into 5 pieces. Train on 4, check on the 5th,and repeat so each piece gets a turn. We use the average error to choose settings (like the lasso penalty) without touching the test set.
upz_folds <- vfold_cv(upz_train, v = 5, strata = poverty_hcr)


#4. Recipe: how to prepare the data before modeling
# - names, codes and the rural label are kept for later but NOT used as predictors
# - ntl_2016 is dropped: it's almost a copy of ntl_2015 (correlation 0.998) / thoughts?
# - nightlights, population, density and area are very skewed (a few huge
#   values), so we log them. offset = 0.01 because some lights are exactly 0.
# - normalize puts every predictor on the same scale (mean 0, sd 1). Lasso and
#   KNN need this; otherwise big-number columns would dominate.
upz_recipe <- recipe(poverty_hcr ~ ., data = upz_train) |>
  update_role(upaz_code, division, district, upazila, rural,
              new_role = "id") |>
  step_rm(ntl_2016, ntl_2015) |>
  step_log(total_pop, pop_density, area_km2, offset = 0.01) |>
  step_log(ntl_2013, offset = 0.00035) |>
  step_zv(all_predictors()) |>
  step_normalize(all_predictors())


#5. The three models
# Lasso: a linear regression that shrinks unhelpful predictors to zero.
# penalty = how hard it shrinks.
lasso_spec <- linear_reg(penalty = tune(), mixture = 1) |>
  set_engine("glmnet")

# KNN: predicts an upazila's poverty as the average of the k most similar
# upazilas. neighbors = k.
knn_spec <- nearest_neighbor(neighbors = tune()) |>
  set_engine("kknn") |>
  set_mode("regression")

# Regression tree: splits the data into groups with yes/no questions
# questions like "is electricity > 40%?". cost_complexity and tree_depth control how big
# the tree can grow (too big = memorizes the training data).
tree_spec <- decision_tree(cost_complexity = tune(), tree_depth = tune()) |>
  set_engine("rpart") |>
  set_mode("regression")


#6. Tune each model with cross-validation -- A workflow = recipe + model together
lasso_wf <- workflow() |> add_recipe(upz_recipe) |> add_model(lasso_spec)
knn_wf   <- workflow() |> add_recipe(upz_recipe) |> add_model(knn_spec)
tree_wf  <- workflow() |> add_recipe(upz_recipe) |> add_model(tree_spec)

# The values we try for each setting
lasso_grid <- grid_regular(penalty(range = c(-3, 1)), levels = 30)
knn_grid   <- tibble(neighbors = 1:40)
tree_grid  <- grid_regular(cost_complexity(), tree_depth(range = c(2, 10)),
                           levels = 5)

# Fit every setting on every fold (takes under a minute).
# A warning about "estimate is constant" is fine: at the biggest lasso
# penalties every predictor is shrunk to 0, so it predicts the same number
# for everyone and R-squared can't be computed.
lasso_res <- tune_grid(lasso_wf, resamples = upz_folds, grid = lasso_grid)
knn_res   <- tune_grid(knn_wf,   resamples = upz_folds, grid = knn_grid)
tree_res  <- tune_grid(tree_wf,  resamples = upz_folds, grid = tree_grid)

# How the error changes with each setting
autoplot(lasso_res)
autoplot(knn_res)
autoplot(tree_res)


# 7. Compare the models 
# RMSE = typical size of a prediction error, in poverty percentage points.
# Lower is better.
cv_results <- bind_rows(
  show_best(lasso_res, metric = "rmse", n = 1) |> mutate(model = "lasso"),
  show_best(knn_res,   metric = "rmse", n = 1) |> mutate(model = "knn"),
  show_best(tree_res,  metric = "rmse", n = 1) |> mutate(model = "tree")
) |>
  select(model, cv_rmse = mean, std_err) |>
  arrange(cv_rmse)

cv_results


#8. Final check on the test set 
# Take the model with the lowest CV RMSE, lock in its best settings, train it on the full training set and score it on the hidden test set.
best_name <- cv_results$model[1]

best_wf <- list(lasso = lasso_wf, knn = knn_wf, tree = tree_wf)[[best_name]]
best_res <- list(lasso = lasso_res, knn = knn_res, tree = tree_res)[[best_name]]

final_wf  <- finalize_workflow(best_wf, select_best(best_res, metric = "rmse"))
final_fit <- last_fit(final_wf, upz_split)

best_name
collect_metrics(final_fit)   # test RMSE and R-squared


#9. Is the model worse for rural upazilas?
test_preds <- collect_predictions(final_fit) |>
  bind_cols(upz_test |> select(upaz_code, upazila, district, division, rural)) |>
  mutate(error = .pred - poverty_hcr)

test_preds |>
  group_by(rural) |>
  rmse(truth = poverty_hcr, estimate = .pred)

# Note: the test set has only ~14 urban upazilas, so treat the urban number as rough

# Save the test predictions so we can map the errors later
write_csv(test_preds |> select(-.config),
          "data/processed/test_predictions.csv")

