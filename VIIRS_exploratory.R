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



