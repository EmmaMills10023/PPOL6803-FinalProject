library(terra)
library(sf)

ntl_2015 <- 
  rast("data/VIIRS/VNL_v21_npp_2015_global_vcmslcfg_c202205302300.average_masked.dat.tif")
ntl_2015
plot(ntl_2015)

# Joining geoboundaries & VIIRS
upazilas <- 
  st_read("data/geoBoundaries-BGD-ADM3-all/geoBoundaries-BGD-ADM3_simplified.geojson")

upazilas_vect <- vect(upazilas) #convert to a spatial vector used by terra pkg
upazilas_vect <- project(upazilas_vect, crs(ntl_2015)) #match CRS of both datasets
ntl_bd <- crop(ntl_2015, upazilas_vect) #keep only Bangladesh
ntl_bd <- mask(ntl_bd, upazilas_vect) #removes values outside Bangladesh

plot(ntl_bd)
lines(upazilas_vect)

## Working toward one row per upazila table
ntl_summary <- terra::extract(
  ntl_bd,
  upazilas_vect,
  fun = mean,
  na.rm = TRUE
)


View(ntl_summary)

write.csv(
  ntl_summary,
  "data/VIIRS/ntl_summary_2015.csv",
  row.names = FALSE
)

## same for 2016
ntl_2016 <- 
  rast("data/VIIRS/VNL_v21_npp_2016_global_vcmslcfg_c202205302300.average_masked.dat.tif")
ntl_2016_bd <- crop(ntl_2016, upazilas_vect)
ntl_2016_bd <- mask(ntl_bd, upazilas_vect)

plot(ntl_2016_bd)
lines(upazilas_vect)

ntl_summary_2016 <- terra::extract(
  ntl_2016_bd,
  upazilas_vect,
  fun = mean,
  na.rm = TRUE
)

View(ntl_summary_2016)

write.csv(
  ntl_summary_2016,
  "data/VIIRS/ntl_summary_2016.csv",
  row.names = FALSE
)

#############################################

library(terra)
library(sf)
library(dplyr)


# Read Bangladesh boundaries


upazilas <- st_read(
  "data/geoBoundaries-BGD-ADM3-all/geoBoundaries-BGD-ADM3_simplified.geojson"
)

upazilas_vect <- vect(upazilas)


# Processing 2015 VIIRS


ntl_2015 <- rast(
  "data/VIIRS/VNL_v21_npp_2015_global_vcmslcfg_c202205302300.average_masked.dat.tif"
)

upazilas_2015 <- project(upazilas_vect, crs(ntl_2015))

# Crop and mask to Bangladesh
ntl_2015_bd <- crop(ntl_2015, upazilas_2015)
ntl_2015_bd <- mask(ntl_2015_bd, upazilas_2015)

plot(ntl_2015_bd)
lines(upazilas_2015)

# Convert raster pixels to table
ntl_pixels_2015 <- as.data.frame(
  ntl_2015_bd,
  xy = TRUE,
  na.rm = TRUE
)

# Rename columns
names(ntl_pixels_2015) <- c(
  "longitude",
  "latitude",
  "radiance"
)

# Add observation year
ntl_pixels_2015$year <- 2015

# Export
write.csv(
  ntl_pixels_2015,
  "data/VIIRS/ntl_bangladesh_pixels_2015.csv",
  row.names = FALSE
)


# Processing 2016 VIIRS

ntl_2016 <- rast(
  "data/VIIRS/VNL_v21_npp_2016_global_vcmslcfg_c202205302300.average_masked.dat.tif"
)

upazilas_2016 <- project(upazilas_vect, crs(ntl_2016))

# Crop and mask to Bangladesh
ntl_2016_bd <- crop(ntl_2016, upazilas_2016)

# FIX: mask the 2016 raster, not ntl_bd (2015)
ntl_2016_bd <- mask(ntl_2016_bd, upazilas_2016)

plot(ntl_2016_bd)
lines(upazilas_2016)

# Converting raster pixels to table
ntl_pixels_2016 <- as.data.frame(
  ntl_2016_bd,
  xy = TRUE,
  na.rm = TRUE
)

names(ntl_pixels_2016) <- c(
  "longitude",
  "latitude",
  "radiance"
)

ntl_pixels_2016$year <- 2016

# Export
write.csv(
  ntl_pixels_2016,
  "data/VIIRS/ntl_bangladesh_pixels_2016.csv",
  row.names = FALSE
)


# Combining both years

ntl_pixels_combined <- bind_rows(
  ntl_pixels_2015,
  ntl_pixels_2016
)

write.csv(
  ntl_pixels_combined,
  "data/VIIRS/ntl_bangladesh_pixels_2015_2016.csv",
  row.names = FALSE
)

# Inspect results
View(ntl_pixels_combined)
dim(ntl_pixels_combined)

############################################################################
# 2013 data
ntl_2013 <- rast("/Users/paulluuvanlang/intro_to_data_science_fall2026/assignments/final_project/data/VIIRS/viirs2013.tif")

library(terra)
library(sf)
library(dplyr)


# Defining file paths

viirs_path <- paste0(
  "/Users/paulluuvanlang/",
  "intro_to_data_science_fall2026/",
  "assignments/final_project/data/VIIRS/viirs2013.tif"
)

# This is the intended GitHub repository
repo_path <- paste0(
  "/Users/paulluuvanlang/",
  "intro_to_data_science_fall2026/",
  "assignments/final_project/PPOL6803-FinalProject"
)

# Source boundaries, stored outside the Git repository
boundaries_path <- paste0(
  "/Users/paulluuvanlang/",
  "intro_to_data_science_fall2026/",
  "assignments/final_project/data/",
  "geoBoundaries-BGD-ADM3-all/",
  "geoBoundaries-BGD-ADM3_simplified.geojson"
)


# Loading the VIIRS raster and upazila boundaries

ntl_2013 <- rast(viirs_path)

upazilas <- st_read(boundaries_path)

# Convert sf polygons to terra SpatVector
upazilas_vect <- vect(upazilas)

# Match coordinate reference systems
upazilas_vect <- project(
  upazilas_vect,
  crs(ntl_2013)
)

# Check data
print(ntl_2013)
print(upazilas_vect)

# Crop and mask to Bangladesh

ntl_2013_bd <- crop(
  ntl_2013,
  upazilas_vect
)

ntl_2013_bd <- mask(
  ntl_2013_bd,
  upazilas_vect
)

plot(
  ntl_2013_bd,
  main = "Bangladesh Nighttime Lights — 2013"
)

lines(upazilas_vect)

# Exporting raw pixel-level data locally

ntl_pixels_2013 <- as.data.frame(
  ntl_2013_bd,
  xy = TRUE,
  na.rm = TRUE
)

# Expect one radiance band
stopifnot(ncol(ntl_pixels_2013) == 3)

names(ntl_pixels_2013) <- c(
  "longitude",
  "latitude",
  "radiance"
)

ntl_pixels_2013 <- ntl_pixels_2013 |>
  mutate(year = 2013L)

# Saving locally, outside the Git repository
write.csv(
  ntl_pixels_2013,
  "/Users/paulluuvanlang/intro_to_data_science_fall2026/assignments/final_project/data/VIIRS/ntl_bangladesh_pixels_2013.csv",
  row.names = FALSE
)


# Mean radiance extraction for each upazila

ntl_summary_2013 <- terra::extract(
  ntl_2013_bd,
  upazilas_vect,
  fun = mean,
  na.rm = TRUE
)

names(ntl_summary_2013)[2] <- "mean_radiance"


# Adding geographic identifiers for upazilas

upazila_info <- upazilas |>
  st_drop_geometry() |>
  mutate(ID = row_number())

# Join using the original polygon row position
ntl_tidy_2013 <- ntl_summary_2013 |>
  left_join(
    upazila_info,
    by = "ID"
  ) |>
  mutate(year = 2013L) |>
  relocate(ID, year)

# Review column names and observations
names(ntl_tidy_2013)
head(ntl_tidy_2013)
View(ntl_tidy_2013)

# Checking for missing observations


cat("Number of upazilas:", nrow(ntl_tidy_2013), "\n")

cat(
  "Missing mean radiance values:",
  sum(is.na(ntl_tidy_2013$mean_radiance)),
  "\n"
)

summary(ntl_tidy_2013$mean_radiance)


# Exporting TIDY dataset into Git repository

output_dir <- file.path(
  repo_path,
  "data",
  "processed"
)

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  ntl_tidy_2013,
  file.path(
    output_dir,
    "ntl_upazila_2013.csv"
  ),
  row.names = FALSE
)

output_file <- file.path(
  output_dir,
  "ntl_upazila_2013.csv"
)

file.exists(output_file)

file.info(output_file)$size / 1024^2

# Read back to verify
ntl_check <- read.csv(output_file)

stopifnot(
  nrow(ntl_check) == nrow(upazilas)
)


View(ntl_check)