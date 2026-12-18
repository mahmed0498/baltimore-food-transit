library(sf)
library(dplyr)
library(readr)

dir.create("output", showWarnings = FALSE)

tract_csv_path <- "data/baltimore_region_tracts.csv"

df_raw <- st_read(tract_csv_path, show_col_types = FALSE) %>%
  mutate(
    GEOID = as.character(GEOID),
    total_population = as.double(total_population),
    total_households = as.double(total_households),
    zero_car_households = as.double(zero_car_households),
    snap_households = as.double(snap_households),
    snap_total_households = as.double(snap_total_households),
    median_household_income = as.double(median_household_income),
    poverty_universe = as.double(poverty_universe),
    poverty_population = as.double(poverty_population),
    white_population = as.double(white_population),
    black_population = as.double(black_population),
    asian_population = as.double(asian_population),
    white_non_hispanic_pop = as.double(white_non_hispanic_pop),
    black_non_hispanic_pop = as.double(black_non_hispanic_pop),
    hispanic_population = as.double(hispanic_population)
  ) 
  
df_clean <- df_raw %>%
  mutate(
    median_household_income = median_household_income,
    pct_zero_car_households = (zero_car_households / total_households) * 100,
    pct_snap_households     = (snap_households / total_households) * 100,
    pct_below_poverty       = (poverty_population / poverty_universe) * 100,
    pct_white_non_hispanic = (white_non_hispanic_pop / total_population) * 100,
    pct_black_non_hispanic = (black_non_hispanic_pop / total_population) * 100,
    pct_hispanic           = (hispanic_population / total_population) * 100,
    pct_asian              = (asian_population / total_population) * 100
  )


geojson_path <- "data/baltimore_region_tracts.geojson"
spatial_tracts <- st_read(geojson_path, quiet = TRUE) %>%
  mutate(GEOID = as.character(GEOID))

gdf_clean <- spatial_tracts %>%
  inner_join(df_clean, by = "GEOID") %>%
  st_transform(2248)

write_csv(df_clean, "output/baltimore_region_tracts_clean.csv")
st_write(st_transform(gdf_clean, 4326), "output/baltimore_region_tracts_clean.geojson", delete_dsn = TRUE, quiet = TRUE)

