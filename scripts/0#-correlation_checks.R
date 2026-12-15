library(dplyr)
library(readr)
library(ggplot2)

# Load cleaned 2013 nighttime lights data
ntl_2013 <- read_csv(
  "https://raw.githubusercontent.com/EmmaMills10023/PPOL6803-FinalProject/main/data/processed/ntl_upazila_2013.csv"
)

# Prepare poverty data from geographic matching
poverty_rates <- poverty_map_data |>
  sf::st_drop_geometry() |>
  select(shapeID, poverty_rate)

# Merge by geographic identifier
correlation_data <- ntl_2013 |>
  select(shapeID, mean_radiance) |>
  inner_join(
    poverty_rates,
    by = "shapeID",
    relationship = "one-to-one"
  ) |>
  filter(
    !is.na(mean_radiance),
    !is.na(poverty_rate)
  )

# Calculate Correlations
# Pearson correlation
cor.test(
  correlation_data$mean_radiance,
  correlation_data$poverty_rate,
  method = "pearson"
)

# Spearman correlation
cor.test(
  correlation_data$mean_radiance,
  correlation_data$poverty_rate,
  method = "spearman",
  exact = FALSE
)

# Using log-variance (as we do in the model)
correlation_data <- correlation_data |>
  mutate(log_radiance = log(mean_radiance + 0.01))

cor.test(
  correlation_data$log_radiance,
  correlation_data$poverty_rate,
  method = "pearson"
)
