# =====================================
# ---- Metrocast Data Extraction ---- #
# =====================================

# This script pulls the latest ensemble forecasts from Flu MetroCast Hub for
# the U.S. state of your choice (e.g., Minnesota) and that state's
# metropolitan areas (e.g., Minneapolis, St. Paul, St. Cloud, Rochester, Duluth).

# This script cleans the data and loads relevant packages and any other data
# needed for the digests.

# ========================= 

# ----- Save Parameters -----

my_states <- params$my_states
my_metros <- params$my_metros
current_date <- params$current_date
season_start <- params$season_start
season_end <- params$season_end

# ----- Pull Location Information -----

# Read in list of locations included in metrocast forecasts
my_locations <- getURL("https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/auxiliary-data/locations.csv") |>
  read_csv() |>
  dplyr::filter(location %in% my_states | location %in% my_metros) |>
  dplyr::select(location, state, location_name, location_type, hsa_counties) |> 
  # adding this when testing last season which doesn't have these areas
  dplyr::filter(!location %in% c("nyc","new-york","bear-river","central","davis","salt-lake","san-juan","southeast","southwest",
                                 "summit","tooele","tri-county", "utah-county","wasatch","weber-morgan"))

# ----- Pull Forecast Ensemble -----

# reference date
reference_date <- get_reference_date(current_date)

# ===== OLD USING FOR TESTING =======
# old code compatible with 25-26 ensemble mean CSV

base_ensemble_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/model-output/epiENGAGE-ensemble_mean/"

github_ensemble_url <- str_c(base_ensemble_url, reference_date,"-epiENGAGE-ensemble_mean.csv")

ensemble <- getURL(github_ensemble_url) |>
  read_csv() |>
  dplyr::filter(location %in% my_locations$location)

# ===================================

# base URL for ensemble forecast on metrocast github 
# base_ensemble_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/main/model-output/epiENGAGE-ensemble_short/"
# 
# # final github_ensemble_url with date
# github_ensemble_url <- str_c(base_ensemble_url, reference_date,"-epiENGAGE-ensemble_short.parquet")
# 
# # Pull the latest ensemble forecast
# ensemble <- read_parquet(github_ensemble_url) |> 
#   dplyr::filter(location %in% my_locations$location)

message(paste0("Ensemble forecasts extracted."))

# ----- Pull Actual/Latest Data -----

# URL for latest data on metrocast github

latest_data_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/target-data/latest-data.csv"

# Pull the latest target data (actual + historical)
# Filter for selected locations

actual <- getURL(latest_data_url) |>
  read_csv() |>
  dplyr::filter(location %in% my_locations$location,
                target == "Flu ED visits pct") |>
  mutate(target_end_date = as.Date(target_end_date))

message(paste0("Actual and historical data extracted."))
