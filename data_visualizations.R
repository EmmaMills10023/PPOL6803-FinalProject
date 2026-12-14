library(terra)
library(sf)
library(ggplot2)
library(dplyr)
library(readr)
library(tidyterra)
library(viridis)
library(scales)
library(stringr)

# =====================================================
# MAP 1: BANGLADESH NIGHTTIME LIGHTS (2013)
# =====================================================

# Defining paths

project_dir <- "/Users/paulluuvanlang/intro_to_data_science_fall2026/assignments/final_project"

viirs_file <- file.path(
  project_dir,
  "data/VIIRS/viirs2013.tif"
)

boundaries_file <- file.path(
  project_dir,
  "data/geoBoundaries-BGD-ADM3-all",
  "geoBoundaries-BGD-ADM3_simplified.geojson"
)

# Loading raster and Bangladesh boundaries

ntl_2013 <- rast(viirs_file)

upazilas <- st_read(boundaries_file)

# Ensure the TIFF has one radiance band
stopifnot(nlyr(ntl_2013) == 1)

# Converting polygons and aligning CRS

upazilas_vect <- project(
  vect(upazilas),
  crs(ntl_2013)
)

# Cropping and masking nighttime lights to Bangladesh

ntl_2013_bd <- crop(
  ntl_2013,
  upazilas_vect
)

ntl_2013_bd <- mask(
  ntl_2013_bd,
  upazilas_vect
)

names(ntl_2013_bd) <- "radiance"

# Calculatin 99th percentile of radiance across raster's pixels, and setting 
# display maximum at the 99th percentile so that really bright  
# pixels from overwhelming the color scale.

radiance_max <- terra::global(
  ntl_2013_bd,
  fun = function(x, ...) {
    quantile(x, probs = 0.99, na.rm = TRUE)
  }
)[1, 1]

radiance_max <- as.numeric(radiance_max)

print(radiance_max)

# Nighttime lights map

map_ntl_2013 <- ggplot() +
  tidyterra::geom_spatraster(
    data = ntl_2013_bd,
    maxcell = 500000
  ) +
  geom_sf(
    data = upazilas,
    fill = NA,
    color = "grey75",
    linewidth = 0.08
  ) +
  scale_fill_viridis_c(
    option = "magma",
    limits = c(0, radiance_max),
    oob = scales::squish,
    na.value = "transparent",
    name = "Radiance\n(nW/cm²/sr)"
  ) +
  coord_sf(datum = NA) +
  labs(
    title = "Nighttime Lights in Bangladesh",
    subtitle = "VIIRS Nighttime Lights, 2013",
    caption = "Source: Earth Observation Group"
  ) +
  theme_void()

print(map_ntl_2013)

# Saving map for presentation

output_dir <- file.path(project_dir, "figures")

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

ggsave(
  filename = file.path(
    output_dir,
    "bangladesh_nightlights_2013.png"
  ),
  plot = map_ntl_2013,
  width = 8,
  height = 9,
  dpi = 300,
  bg = "white"
)

###############################################################################
# POVERTY MAP — BANGLADESH, 2013
# ADM2 + ADM3 geographic matching


library(readxl)
library(sf)
library(dplyr)
library(stringr)
library(ggplot2)
library(viridis)

project_dir <- "/Users/paulluuvanlang/intro_to_data_science_fall2026/assignments/final_project"

poverty_file <- file.path(
  project_dir,
  "PPOL6803-FinalProject/data/raw/Poverty Data/poverty_upazila_indicators.xlsx"
)

adm3_file <- file.path(
  project_dir,
  "data/geoBoundaries-BGD-ADM3-all/geoBoundaries-BGD-ADM3_simplified.geojson"
)

adm2_file <- file.path(
  project_dir,
  "data/geoBoundaries-BGD-ADM2-all/geoBoundaries-BGD-ADM2_simplified.geojson"
)

poverty <- read_excel(poverty_file)
upazilas <- st_read(adm3_file, quiet = TRUE)
districts <- st_read(adm2_file, quiet = TRUE)

# Standardizing names
clean_name <- function(x) {
  str_replace_all(str_to_lower(x), "[^a-z0-9]", "")
}

# Known candidate naming corrections
name_corrections <- c(
  "goalandaghat" = "goalanda",
  "golabganj" = "golapganj",
  "noakhalisadarsudharam" = "noakhalisadar",
  "saghatta" = "saghata"
)

# Preparing poverty data
poverty_clean <- poverty |>
  transmute(
    name_clean = clean_name(`Upazila Name`),
    district_clean = clean_name(`Zila Name`),
    poverty_rate = as.numeric(`Poverty headcount ratio (%)`)
  )

# Preparing upazila boundaries
upazilas <- upazilas |>
  mutate(
    polygon_id = row_number(),
    name_clean = recode(
      clean_name(shapeName),
      !!!name_corrections
    )
  )

# Assigning each upazila to its district (using ADM2)
districts <- districts |>
  select(district_name = shapeName)

# Interior points, created in projected coordinates
upazila_points <- upazilas |>
  st_transform(3857) |>
  st_point_on_surface() |>
  st_transform(st_crs(districts))

# Spatially identifying each upazila's district
district_matches <- st_join(
  upazila_points,
  districts,
  join = st_within
)

# Verifying polygon-district matches
stopifnot(nrow(district_matches) == nrow(upazilas))

upazilas <- upazilas |>
  mutate(
    district_clean = clean_name(district_matches$district_name)
  )

cat(
  "Missing district assignments:",
  sum(is.na(upazilas$district_clean)), "\n"
)

# Matching upazilas with unique names first

unique_names <- upazilas |>
  st_drop_geometry() |>
  count(name_clean) |>
  filter(n == 1) |>
  pull(name_clean)

poverty_unique <- poverty_clean |>
  add_count(name_clean) |>
  filter(n == 1, name_clean %in% unique_names) |>
  select(name_clean, poverty_rate)

poverty_map_data <- upazilas |>
  left_join(
    poverty_unique,
    by = "name_clean",
    relationship = "many-to-one"
  )

# Matching remaining upazilas using both district & name

# Ensuring there is only one of every poverty district/upazila pair
duplicate_pairs <- poverty_clean |>
  count(district_clean, name_clean) |>
  filter(n > 1)

if (nrow(duplicate_pairs) > 0) {
  print(duplicate_pairs)
  stop("Duplicate district-upazila combinations in poverty data.")
}

poverty_map_data <- poverty_map_data |>
  left_join(
    poverty_clean |>
      rename(poverty_rate_district = poverty_rate),
    by = c("district_clean", "name_clean"),
    relationship = "many-to-one"
  ) |>
  mutate(
    poverty_rate = coalesce(
      poverty_rate,
      poverty_rate_district
    )
  ) |>
  select(-poverty_rate_district)

# Check of matching results

matched <- sum(!is.na(poverty_map_data$poverty_rate))
unmatched <- sum(is.na(poverty_map_data$poverty_rate))
total <- nrow(poverty_map_data)

cat("Total upazilas:", total, "\n")
cat("Matched:", matched, "\n")
cat("Unmatched:", unmatched, "\n")
cat("Match rate:", round(100 * matched / total, 1), "%\n")

stopifnot(total == nrow(upazilas))

# Remaining unmatched names
poverty_map_data |>
  st_drop_geometry() |>
  filter(is.na(poverty_rate)) |>
  select(shapeName, district_clean) |>
  print()

# Poverty map

map_poverty_2013 <- ggplot(poverty_map_data) +
  geom_sf(
    aes(fill = poverty_rate),
    color = "white",
    linewidth = 0.08
  ) +
  scale_fill_viridis_c(
    option = "magma",
    direction = -1,
    na.value = "grey85",
    name = "Poverty rate (%)"
  ) +
  coord_sf(datum = NA) +
  labs(
    title = "Poverty Distribution in Bangladesh",
    subtitle = "Upazila-level poverty rates, 2013",
    caption = paste0(
      "Source: Poverty indicators and geoBoundaries | ",
      unmatched, " of ", total, " upazilas unmatched (grey)"
    )
  ) +
  theme_void(base_size = 13)

print(map_poverty_2013)

# 9. Save the map

output_dir <- file.path(project_dir, "figures")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  file.path(output_dir, "bangladesh_poverty_2013(1).png"),
  plot = map_poverty_2013,
  width = 8,
  height = 9,
  dpi = 300,
  bg = "white"
)




