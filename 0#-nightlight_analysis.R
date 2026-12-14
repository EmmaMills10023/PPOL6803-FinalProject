# Doing Variable Analysis

install.packages(c("DALEX", "DALEXtra"))  # run once if not installed
library(tidymodels)
library(DALEX)
library(DALEXtra)

#====================
# EDIT HERE ONLY:
# (Note: Coded fitted workflow here as only best model is fitted in modeling R script)
model_obj_lasso <- finalize_workflow(lasso_wf, select_best(lasso_res, metric = "rmse")) |> fit(upz_train) # HERE: fitted workflow
model_obj_reg_tree <- finalize_workflow(tree_wf, select_best(tree_res, metric = "rmse")) |> fit(upz_train) # HERE: fitted workflow
model_obj_knn <- finalize_workflow(knn_wf, select_best(knn_res, metric = "rmse")) |> fit(upz_train)  # HERE: fitted workflow
model_data <- upz_train # HERE: dataframe used to train model
outcome_var <- "poverty_hcr" # HERE: outcome variable name (as a string)
nl_var <- "ntl_2015" # HERE: nightlights variable name (as a string)
n_obs <- 100 # number of observations to sample for ICE plots
n_grid <- 30 # number of grid points for PDP plots
#================


# Question: How important is nightlights to our model?

var_analysis <- function(model_obj, model_name) {
  # Create a DALEX explainer object
  explainer <- explain_tidymodels(
    model = model_obj,
    data = model_data |>
      select(-all_of(outcome_var)), # using -all_of() because outcome_var is a string
    y = model_data[[outcome_var]], # similarly, using [[ ]] to get column by the assigned string name
    label = model_name
  )
  
  # ICE
  ice_data <- predict_profile(
    explainer,
    new_observation = slice_sample(model_data, n = n_obs),
    variables = nl_var
  )
  
  # PDP
  pdp_data <- model_profile(
    explainer,
    N = n_obs,
    variables = nl_var,
    grid_points = n_grid
  )
  
  # PDP + ICE
  ggplot() +
    geom_line(
      data = as.data.frame(ice_data), 
      aes(x = .data[[nl_var]], # using this because nl_var is a string
      y = `_yhat_`, 
      group = `_ids_`), 
      alpha = 0.4, color = "gray50") +
    geom_line(
      data = pdp_data$agr_profiles, # pdp_data is a list, and agr_profiles gives us the PDP line
      aes(x = `_x_`, 
      y = `_yhat_`), 
      color = "blue", 
      linewidth = 1) +
    scale_x_log10() +
    labs(
      title = paste("PDP + ICE Plot:", model_name), 
      subtitle = "Individual profiles in gray, average profile in blue",
      x = "Nightlights (log scale)", 
      y = "Predicted Poverty Rate")
}

var_analysis(model_obj_lasso, "Lasso")
ggsave("LASSO PDP + ICE Plot.png")

var_analysis(model_obj_reg_tree, "Regression Tree") # 3 leafs in regression tree, so 3 ICE lines
ggsave("REG TREE PDP + ICE Plot.png")

var_analysis(model_obj_knn, "KNN")
ggsave("KNN PDP + ICE Plot.png")



