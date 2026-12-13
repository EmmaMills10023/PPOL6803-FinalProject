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

# --------------------------------
# 1. Read Bangladesh boundaries
# --------------------------------

upazilas <- st_read(
  "data/geoBoundaries-BGD-ADM3-all/geoBoundaries-BGD-ADM3_simplified.geojson"
)

upazilas_vect <- vect(upazilas)

# --------------------------------
# 2. Process 2015 VIIRS
# --------------------------------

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

# --------------------------------
# 3. Process 2016 VIIRS
# --------------------------------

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

# Convert raster pixels to table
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

# --------------------------------
# 4. Combine both years
# --------------------------------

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

