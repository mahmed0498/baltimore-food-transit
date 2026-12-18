# JAVA REQUIREMENTS FOR R5R
# Uncomment these lines and run if you experience errors about Java Version

# options(java.parameters = "-Xmx6G") ## might have to set this for your architecture
# if (!requireNamespace("rJavaEnv", quietly = TRUE)) install.packages("rJavaEnv") 
# rJavaEnv::java_quick_install(version = 21) 
# rJavaEnv::java_env_set(version = 21)

library(sf)
library(dplyr)
library(readr)
library(purrr)

dir.create("output", showWarnings = FALSE)
dir.create("data_pre", showWarnings = FALSE)
dir.create("data_post", showWarnings = FALSE)

# JHU Rational Decay Function
# 45 minutes max time
decay_jhu_rational <- function(t_mins, t_max = 45.0) {
  pmax(0.0, (2.0 * t_max) / (t_max + t_mins) - 1.0)
}

# OSM Shop Weight Mapping (Healthy Food Availability Index - HFAI)
shop_weight_map <- c(
  "supermarket" = 1.00,
  "convenience" = 0.15
)

get_store_weight <- function(shop_tag) {
  tag <- tolower(trimws(as.character(shop_tag)))
  # use 0.5 for all other markets since no hfai score exists for these
  # in reality these would vary
  if (tag %in% names(shop_weight_map)) shop_weight_map[[tag]] else 0.50
  
}

# Empirical ARIES Transit Reliability Multipliers
# 1 + (over spacing percentage * over spacing avg delay +
#      cancellation percentage * cancellation avg delay) /
#     40 trip time
aries_bus_delay <- 1 + ((0.44 * 25) + (0.2 * 15)) / (40) 
aries_brt_delay <- 1 + ((0.25 * 6) + (0.05 * 8)) / (40) 
aries_lrt_delay <- 1.00   # Light Rail assumes 100% reliability

# Load Census Tracts
tract_path <- "output/baltimore_region_tracts_clean.geojson"
tract_gdf <- st_read(tract_path, quiet = TRUE) %>% mutate(GEOID = as.character(GEOID)) %>% st_transform(2248)

grocery_path <-  "data/OSM_grocery_stores.geojson"
grocery_gdf <- st_read(grocery_path, quiet = TRUE) %>% st_transform(2248)

# Map Type of shop to scores
if (!"shop" %in% names(grocery_gdf)) grocery_gdf$shop <- "supermarket"
grocery_gdf$id <- as.character(seq_len(nrow(grocery_gdf)))
grocery_gdf$weight <- map_dbl(grocery_gdf$shop, get_store_weight)

#caclulate centroids
tract_centroids <- st_centroid(tract_gdf)
tract_centroids$id <- tract_centroids$GEOID

# Identify 0.5-mile Red Line Station Catchment Corridor
redline_gtfs <- "data/redline_gtfs.zip"
if (file.exists(redline_gtfs)) {
  stops_df <- read_csv(unz(redline_gtfs, "stops.txt"), show_col_types = FALSE)
  stops_gdf <- st_as_sf(stops_df, coords = c("stop_lon", "stop_lat"), crs = 4326) %>% st_transform(2248)
  dist_matrix_stops <- st_distance(tract_centroids, stops_gdf)
  
  # find minimum distance from red line stops to each census centroid
  min_dist_ft <- apply(dist_matrix_stops, 1, min) 
  tract_gdf$is_redline_corridor <- min_dist_ft <= (0.5 * 5280)
} else {
  tract_gdf$is_redline_corridor <- FALSE
}

osm_pbf <- "data/maryland-261209.osm.pbf"
base_gtfs <- c("data/gtfs_localbus.zip", "data/gtfs_lightrail.zip", "data/mdotmta_gtfs_commuterbus.zip", "data/mdotmta_gtfs_marc.zip")

has_r5r <- requireNamespace("r5r", quietly = TRUE) && file.exists(osm_pbf)

if (has_r5r) {
  # Create directories for GTFS feeds for Pre and Post Red Line Transit network
  file.copy(osm_pbf, "data_pre/", overwrite = TRUE)
  file.copy(osm_pbf, "data_post/", overwrite = TRUE)
  
  
  for (f in base_gtfs) {
    if (file.exists(f)) {
      file.copy(f, "data_pre/", overwrite = TRUE)
      file.copy(f, "data_post/", overwrite = TRUE)
    }
  }
  if (file.exists(redline_gtfs)) {
    file.copy(redline_gtfs, "data_post/", overwrite = TRUE)
  }
  
  origins_wgs <- st_transform(tract_centroids, 4326)[, c("id", "geometry")]
  destinations_wgs <- st_transform(grocery_gdf, 4326)[, c("id", "geometry")]
  
  r5_pre  <- r5r::build_network(data_path = "data_pre", verbose = FALSE)
  r5_post <- r5r::build_network(data_path = "data_post", verbose = FALSE)
  
  #Departure time modeled on September 1, 2026 at 8AM
  dep_time <- as.POSIXct("2026-09-01 08:00:00")
  
  # This function creates an r5r object and calculates the gravity score
  
  calc_r5_gravity <- function(r5_core, multiplier_mode = "bus" ) {
    ttm <- r5r::travel_time_matrix(
      r5r_core = r5_core,
      origins = origins_wgs,
      destinations = destinations_wgs,
      mode = c("WALK", "TRANSIT"),
      departure_datetime = dep_time,
      max_trip_duration = 60L # allow 60 min trip duration, will filter later
    )
    
    tt_col <- if ("travel_time_p50" %in% names(ttm)) "travel_time_p50" else "travel_time"
    ttm <- ttm %>% filter(!is.na(.data[[tt_col]]))
    
    # Tranit Mode Delay
    # applied to red line corridors only
    corridor_ids <- tract_gdf$GEOID[tract_gdf$is_redline_corridor]
    
    if (multiplier_mode == "brt") {
      ttm <- ttm %>% mutate(multiplier = if_else(from_id %in% corridor_ids, aries_brt_delay, aries_bus_delay))
    } else if (multiplier_mode == "lrt") {
      ttm <- ttm %>% mutate(multiplier = if_else(from_id %in% corridor_ids, aries_lrt_delay, aries_bus_delay))
    } else {
      ttm <- ttm %>% mutate(multiplier = aries_bus_delay)
    }
    
    # Apply delay, filter for results < 45 minutes
    ttm <- ttm %>%
      mutate(mins = .data[[tt_col]] * multiplier) %>%
      filter(mins <= 45.0)
    
    # Apply weights per grocery store
    weight_dict <- setNames(grocery_gdf$weight, grocery_gdf$id)
    ttm$weight <- weight_dict[ttm$to_id]
    
    # Apply time impedance function
    ttm$decay <- decay_jhu_rational(ttm$mins, t_max = 45.0)
    
    # Combine both weights for 
    ttm$gravity_comp <- ttm$weight * ttm$decay
    
    # Caclulate per census centroid from_id
    res <- ttm %>%
      group_by(from_id) %>%
      # Sum gravity scores per food store per centroid
      summarise(gravity_score = sum(gravity_comp), .groups = "drop") %>%
      rename(GEOID = from_id)
    
    scores <- setNames(rep(0.0, nrow(tract_gdf)), tract_gdf$GEOID)
    scores[res$GEOID] <- res$gravity_score
    return(unname(scores))
  }
  
  # Caclulate for each mode and network configuration
  score_pre  <- calc_r5_gravity(r5_pre, multiplier_mode = "bus")
  score_brt  <- calc_r5_gravity(r5_post, multiplier_mode = "brt")
  score_lrt  <- calc_r5_gravity(r5_post, multiplier_mode = "lrt")
  
  r5r::stop_r5(r5_pre)
  r5r::stop_r5(r5_post)
  
}

# Assign Gravity Scores
tract_gdf$gravity_score_pre<- score_pre
tract_gdf$gravity_score_brt <- score_brt
tract_gdf$gravity_score_lrt <- score_lrt

# Compute Gains and Differences
tract_gdf <- tract_gdf %>%
  mutate(
    gravity_gain_brt = gravity_score_brt - gravity_score_pre,
    gravity_gain_lrt = gravity_score_lrt - gravity_score_pre,
    lrt_dif_brt = gravity_score_lrt - gravity_score_brt,
    pct_gain_brt     = if_else(gravity_score_pre > 0, (gravity_gain_brt / gravity_score_pre) * 100, 0),
    pct_gain_lrt     = if_else(gravity_score_pre > 0, (gravity_gain_lrt / gravity_score_pre) * 100, 0),
    pct_gain_lrt_diff_brt = pct_gain_lrt - pct_gain_brt
  )

export_df <- st_drop_geometry(tract_gdf)
write_csv(export_df, "output/baltimore_tracts_r5r_food_access.csv")
st_write(st_transform(tract_gdf, 4326), "output/baltimore_tracts_r5r_food_access.geojson", delete_dsn = TRUE, quiet = TRUE)

