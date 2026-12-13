# Doing Variable Analysis

install.packages(c("DALEX", "DALEXtra"))  # run once if not installed
library(tidymodels)
library(DALEX)
library(DALEXtra)

#====================
# EDIT HERE ONLY:
model_obj_lasso <-  # HERE: fitted workflow (AKA output of fit())
model_obj_reg_tree <-  # HERE: fitted workflow (AKA output of fit())
model_obj_knn <-  # HERE: fitted workflow (AKA output of fit())
model_data <- # HERE: dataframe used to train model
outcome_var <- # HERE: outcome variable name (as a string)
nl_var <- # HERE: nightlights variable name (as a string)
n_obs <- 100 # number of observations to sample for ICE plots
n_grid <- 10 # number of grid points for PDP plots
#================


# Question: How important is nightlights to our model?

var_analysis <- function(model_obj) {
  # Create a DALEX explainer object
  explainer <- explain_tidymodels(
    model = model_obj,
    data = model_data |>
      select(-all_of(outcome_var)), # using -all_of() because outcome_var is a string
    y = model_data[[outcome_var]], # similarly, using [[ ]] to get column by the assigned string name
    label = "Model"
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
      data = as.dataframe(ice_data), 
      aes(x = .data[[nl_var]], 
      y = `_yhat_`, 
      group = `_ids_`), 
      alpha = 0.2, color = "gray50") +
    geom_line(
      data = as.dataframe(pdp_data), 
      aes(x = `_x_`, 
      y = `_yhat_`), 
      color = "blue", 
      linewidth = 1) +
    labs(
      title = "PDP + ICE Plot", 
      subtitle = "Individual profiles in gray, average profile in blue",
      x = "Nightlights", 
      y = "Predicted Outcome")
}

var_analysis(model_obj_lasso)
var_analysis(model_obj_reg_tree)
var_analysis(model_obj_knn)


