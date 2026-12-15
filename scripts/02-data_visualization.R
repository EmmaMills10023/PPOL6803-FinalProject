# Final Project
# 02 - Visualize Data

library(sf)
library(tidyverse)
library(jsonlite)


# Map Poverty Rates to Upazilas
ggplot(wb_bg_poverty) +
  geom_sf(mapping = aes(fill = PovHcP))
