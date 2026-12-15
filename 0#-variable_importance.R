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
  train = upz_test,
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
  train = upz_test,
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
  train = upz_test,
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


# Need to make wide dataset to order by KNN importance
vi_all_wide <- bind_rows(
  mutate(lasso_vi, Model = "Lasso"),
  mutate(reg_tree_vi, Model = "Regression Tree"),
  mutate(knn_vi, Model = "KNN")
) |>
  select(Variable, Model, Importance) |>
  pivot_wider(names_from = Model, values_from = Importance) |>
  arrange(-KNN)

vi_all_long <- vi_all_wide |>
  pivot_longer(-Variable, names_to = "Model", values_to = "Importance") |>
  group_by(Model) |>
  mutate(Share = Importance / sum(Importance)) |>
  ungroup() |>
  mutate(Variable = fct_reorder(Variable, Share, .fun = mean))


# Columns for Variable Importance
vi_col <- ggplot() +
  geom_col(vi_all_long, mapping =
             aes(x = Share, y = Variable), fill = "#003DA5") + # from GT colors. Hoya Saxa!
  facet_wrap(~Model) +
  labs(x = "Share of total permutation importance", y = NULL) +
  theme_minimal()

vi_col
ggsave("vi_col.png")

# Heatmap
vi_heat <- ggplot() +
  geom_tile(vi_all_long, mapping =
              aes(fill = Share, x = Model, y = Variable)) +
  scale_fill_gradient(low = "white", high = "#003DA5", labels = percent) +
  scale_x_discrete(position = "top") + # Put model name at top 
  geom_text(vi_all_long, mapping = aes(x = Model, y = Variable, label =
    if_else( # Needed to make only non-zero percentages show up
      Share > 0,
      scales::percent(Share, accuracy = 1),
      ""
    )
  ), size = 3) +
  theme(panel.grid = element_blank()) + # remove gridlines 
labs(
  fill = "Share of \nImportance"
)  

vi_heat

ggsave("vi_heatmap.png")




