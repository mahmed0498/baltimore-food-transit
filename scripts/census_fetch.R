library(tidycensus)
library(tigris)
library(dplyr)
library(readr)

options(tigris_use_cache = TRUE)

#Update with US Census Bureau API Key
api_key <- Sys.getenv("") # <-----------
if (nchar(api_key) > 0) {
  census_api_key(api_key)
}

vars <- c(
  total_population         = "B01003_001",
  total_households         = "B08201_001",
  zero_car_households      = "B08201_002",
  snap_total_households    = "B22003_001",
  snap_households          = "B22003_002",
  median_household_income  = "B19013_001",
  poverty_universe         = "B17001_001",
  poverty_population       = "B17001_002",
  white_population         = "B02001_002",
  black_population         = "B02001_003",
  asian_population         = "B02001_005",
  white_non_hispanic_pop   = "B03002_003",
  black_non_hispanic_pop   = "B03002_004",
  hispanic_population      = "B03002_012"
)

dir.create("data", showWarnings = FALSE)

#Baltimore County and Baltimore City
acs_data <- get_acs(
  geography = "tract",
  variables = vars,
  state = "MD",
  county = c("510", "005"),
  year = 2022,
  survey = "acs5",
  output = "wide"
)

df_clean <- acs_data %>%
  select(
    GEOID,
    NAME,
    total_population = total_populationE,
    total_households = total_householdsE,
    zero_car_households = zero_car_householdsE,
    snap_total_households = snap_total_householdsE,
    snap_households = snap_householdsE,
    median_household_income = median_household_incomeE,
    poverty_universe = poverty_universeE,
    poverty_population = poverty_populationE,
    white_population = white_populationE,
    black_population = black_populationE,
    asian_population = asian_populationE,
    white_non_hispanic_pop = white_non_hispanic_popE,
    black_non_hispanic_pop = black_non_hispanic_popE,
    hispanic_population = hispanic_populationE
  )

write_csv(df_clean, "data/baltimore_region_tracts.csv")

tract_shapes <- tracts(state = "MD", county = c("510", "005"), year = 2022, cb = TRUE)
sf::st_write(tract_shapes, "data/baltimore_region_tracts.geojson", delete_dsn = TRUE)
