# Variable Importance

library(vip)
library(tidymodels)

#====================
# EDIT HERE ONLY:
model_obj_lasso <-  # HERE: fitted workflow (AKA output of fit())
model_obj_reg_tree <-  # HERE: fitted workflow (AKA output of fit())
model_obj_knn <-  # HERE: fitted workflow (AKA output of fit())
n_features <-  # HERE: number of features to display in the plot
#===================


# LASSO
vip(
  object = extract_fit_parsnip(model_obj_lasso), # Fitted LASSO Model here
  num_features = n_features, # number of features
  geom = "bar",
  horizontal = TRUE
)


# Regression Tree
vip(
  object = extract_fit_parsnip(model_obj_reg_tree), # Fitted regression tree model  here
  num_features = n_features, # number of features
  geom = "bar",
  horizontal = TRUE
)


# KNN
vip(
  object = extract_fit_parsnip(model_obj_knn), # Fitted KNN model here
  num_features = n_features, # number of features
  geom = "bar",
  horizontal = TRUE
)







