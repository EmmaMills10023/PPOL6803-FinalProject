# Final Project
# 05 - Evaluate model 
# Using best model, KNN 


# Determine baseline and compare our model 
baseline_preds <- upz_test %>% 
  mutate(.pred = mean(upz_train$poverty_hcr))

baseline_preds %>% 
  rmse(truth = poverty_hcr, estimate = .pred) 

test_preds %>%
  summarise(
    rmse = rmse_vec(poverty_hcr, .pred),
    mae = mae_vec(poverty_hcr, .pred), 
    rsq = rsq_vec(poverty_hcr, .pred)
  )

final_fit %>%
  collect_metrics()

# Evaluation of model: visual
ggplot(test_preds, aes(x = poverty_hcr, y = .pred, color = rural)) +
  geom_point(alpha = 0.7, size = 2.5) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "gray40"
  ) +
  coord_equal() +
  labs(
    title = "Observed vs. predicted poverty rates",
    subtitle = paste("Final model:", best_name),
    x = "Observed poverty rate (%)",
    y = "Predicted poverty rate (%)",
    color = "Upazila type"
  ) +
  theme_minimal()

test_preds |>
  mutate(poverty_quartile = ntile(poverty_hcr, 4)) |>
  group_by(poverty_quartile) |>
  summarise(
    n = n(),
    actual_mean = mean(poverty_hcr),
    predicted_mean = mean(.pred),
    rmse = rmse_vec(poverty_hcr, .pred),
    mae = mae_vec(poverty_hcr, .pred),
    mean_error = mean(error)
  )

# Evaluation of model: statistics
# 1. Overall
test_preds %>%
  summarise(
    rmse = rmse_vec(poverty_hcr, .pred),
    mae = mae_vec(poverty_hcr, .pred),
    rsq = rsq_vec(poverty_hcr, .pred)
  )
# 2. Urban vs rural 
test_preds %>%
  group_by(rural) %>%
  summarise(
    n=n(), 
    actual_mean = mean(poverty_hcr), 
    predicted_mean = mean(.pred), 
    rmse = rmse_vec(poverty_hcr, .pred), 
  )

# Considering limitations
## 1. Nearby upazilas may be similar, so try cross-validation folds by division and see if results are different

# Check existing model by division
test_preds |>
  group_by(division) |>
  rmse(truth = poverty_hcr, estimate = .pred)

# Re-fold by division, evaluate new knn model 
upazilas %>%
  group_by(division) %>%
  count()

set.seed(1616)

upz_region_split <- initial_split(upazilas, prop = 0.8, strata = division)
upz_region_train <- training(upz_region_split)
upz_region_test  <- testing(upz_region_split)

upz_region_folds <- vfold_cv(upz_region_train, v = 5, strata = poverty_hcr)

upz_region_recipe <- recipe(poverty_hcr ~ ., data = upz_region_train) |>
  update_role(upaz_code, division, district, upazila, rural,
              new_role = "id") |>
  step_rm(ntl_2016) |>
  step_log(ntl_2015, total_pop, pop_density, area_km2, offset = 0.01) |>
  step_zv(all_predictors()) |>
  step_normalize(all_predictors())

lasso_spec <- linear_reg(penalty = tune(), mixture = 1) |>
  set_engine("glmnet")


knn_spec <- nearest_neighbor(neighbors = tune()) |>
  set_engine("kknn") |>
  set_mode("regression")

tree_spec <- decision_tree(cost_complexity = tune(), tree_depth = tune()) |>
  set_engine("rpart") |>
  set_mode("regression")


#6. Tune each model with cross-validation -- A workflow = recipe + model together
lasso_wf <- workflow() |> add_recipe(upz_region_recipe) |> add_model(lasso_spec)
knn_wf   <- workflow() |> add_recipe(upz_region_recipe) |> add_model(knn_spec)
tree_wf  <- workflow() |> add_recipe(upz_region_recipe) |> add_model(tree_spec)

# The values we try for each setting
lasso_grid <- grid_regular(penalty(range = c(-3, 1)), levels = 30)
knn_grid   <- tibble(neighbors = 1:40)
tree_grid  <- grid_regular(cost_complexity(), tree_depth(range = c(2, 10)),
                           levels = 5)

# Fit every setting on every fold (takes under a minute).
# A warning about "estimate is constant" is fine: at the biggest lasso
# penalties every predictor is shrunk to 0, so it predicts the same number
# for everyone and R-squared can't be computed.
lasso_res <- tune_grid(lasso_wf, resamples = upz_region_folds, grid = lasso_grid)
knn_res   <- tune_grid(knn_wf,   resamples = upz_region_folds, grid = knn_grid)
tree_res  <- tune_grid(tree_wf,  resamples = upz_region_folds, grid = tree_grid)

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
final_region_fit <- last_fit(final_wf, upz_region_split)

best_name
collect_metrics(final_region_fit)   # test RMSE and R-squared

test_region_preds <- collect_predictions(final_region_fit) |>
  bind_cols(upz_region_test |> select(upaz_code, upazila, district, division, rural)) |>
  mutate(error = .pred - poverty_hcr)

test_region_preds |>
  group_by(division) |>
  rmse(truth = poverty_hcr, estimate = .pred)

## RMSE is lower when we strata by region
ggplot(test_region_preds, aes(x = poverty_hcr, y = .pred, color = division)) +
  geom_point(alpha = 0.7, size = 2.5) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "gray40"
  ) +
  coord_equal() +
  labs(
    title = "Observed vs. predicted poverty rates",
    subtitle = paste("Final model:", best_name),
    x = "Observed poverty rate (%)",
    y = "Predicted poverty rate (%)",
    color = "Upazila division"
  ) +
  theme_minimal()

