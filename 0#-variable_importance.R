# Variable Importance

library(vip)

#====================
# EDIT HERE ONLY:
model_obj_lasso <-  finalize_workflow(lasso_wf, select_best(lasso_res, metric = "rmse")) |> fit(upz_train)# HERE: fitted workflow (AKA output of fit())
model_obj_reg_tree <-  finalize_workflow(tree_wf, select_best(tree_res, metric = "rmse")) |> fit(upz_train) # HERE: fitted workflow (AKA output of fit())
model_obj_knn <- finalize_workflow(knn_wf, select_best(knn_res, metric = "rmse")) |> fit(upz_train)   # HERE: fitted workflow (AKA output of fit())
n_features <- 26 # HERE: number of features to display in the plot
#===================

# We use vi_permute() because it's model agnostic. 
# Using vi() or vip() uses model-specific metrics.
# If we used these functions, our outputs would not be comparable, as
# metrics will be different. Not to mention that KNN does not have a model-
# specific metric. 
# vi_permute shuffles the observations within a feature and then measures
# how much RSME changes. 


# List features we actually use
# Columns the recipe actually uses as predictors
features <- setdiff(names(upz_train),
                    c("poverty_hcr", # outcome
                      "upaz_code", "division", "district", "upazila", "rural", # id role
                      "ntl_2016")) # removed by step_rm

# LASSO
## Write function that can be pulled within the vip() function
## This makes a predict wrapper out of the object argument in vip()
## And then pulls the .pred variable
## Using example from Datanovia textbook on Variable Importance
pred_wrapper_lasso_func <- function(object, newdata){
  predict(object, new_data = newdata)$.pred
}

lasso_vi <- vi_permute(
  object = model_obj_lasso,
  train = upz_train,
  target = "poverty_hcr",
  metric = "rmse",
  pred_wrapper = pred_wrapper_lasso_func,
  nsim = 25
) |>
filter(Variable %in% features) # only use variables from the model

arrange(lasso_vi, -Importance)

vip(
  lasso_vi,
  num_features = n_features,
  geom         = "bar",
  horizontal   = TRUE
)


# Regression Tree
pred_wrapper_reg_tree_func <- function(object, newdata){
  predict(object, new_data = newdata)$.pred
}

reg_tree_vi <- vi_permute(
  object = model_obj_reg_tree,
  train = upz_train,
  target = "poverty_hcr",
  metric = "rmse",
  pred_wrapper = pred_wrapper_reg_tree_func,
  nsim = 25
) |>
filter(Variable %in% features) # only use variables from the model

arrange(reg_tree_vi, -Importance)

vip(
  reg_tree_vi,
  num_features = n_features,
  geom         = "bar",
  horizontal   = TRUE
)


# KNN
pred_wrapper_knn_func <- function(object, newdata){
  predict(object, new_data = newdata)$.pred
}

knn_vi <- vi_permute(
  object = model_obj_knn,
  train = upz_train,
  target = "poverty_hcr",
  metric = "rmse",
  pred_wrapper = pred_wrapper_knn_func,
  nsim = 25
) |>
filter(Variable %in% features) # only use variables from the model

arrange(knn_vi, -Importance) 

vip(
  knn_vi,
  num_features = n_features,
  geom         = "bar",
  horizontal   = TRUE
)

