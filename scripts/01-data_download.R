# Final Project
# 01 - Download Data

library(sf)
library(tidyverse)
library(jsonlite)

dir.create("data", showWarnings = FALSE)
dir.create("data/raw", showWarnings = FALSE)
dir.create("data/processed", showWarnings = FALSE)

dir.create("scripts", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)


# Download geoBoundaries metadata
url <- "https://www.geoboundaries.org/api/current/gbOpen/BGD/ADM3/"
metadata <- fromJSON(url)
str(metadata)

# Download and check boundaries 
boundary_url <- metadata$simplifiedGeometryGeoJSON
bangladesh_boundaries <- st_read(boundary_url)
nrow(bangladesh_boundaries)
names(bangladesh_boundaries)

# Save boundaries 
st_write(bangladesh_boundaries, "data/raw/bangladesh_upazilas.gpkg")
wb_bg_poverty <- st_read("data/raw/gis_data/shp/Bangladesh_Upazilas.shp")

# Read Nightlight Data
ntl <- read.csv("ntl_summary_2015.csv")

     