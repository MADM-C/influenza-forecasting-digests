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

my_state <- params$my_state
my_metros <- params$my_metros
current_date <- params$current_date
season_start <- params$season_start
season_end <- params$season_end

# ----- Pull Location Information -----

# Read in list of locations included in metrocast forecasts
my_locations <- getURL("https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/auxiliary-data/locations.csv") |>
  read_csv() |>
  dplyr::filter(location %in% str_to_lower(my_state) | location %in% my_metros) |>
  pull(location)

# # ----- Pull Forecast Ensemble -----
# 
# # base URL for ensemble forecast on metrocast github
base_ensemble_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/model-output/epiENGAGE-ensemble_mean/"

# # reference date
reference_date <- get_reference_date(current_date)

# # final github_ensemble_url with date
github_ensemble_url <- str_c(base_ensemble_url, reference_date,"-epiENGAGE-ensemble_mean.csv")

# # Pull the latest ensemble forecast
ensemble <- getURL(github_ensemble_url) |>
  read_csv() |>
  dplyr::filter(location %in% my_locations)

message(paste0("Ensemble forecasts extracted for ", my_state,"."))

# # ----- Pull Actual/Latest Data -----

# # URL for latest data on metrocast github

latest_data_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/target-data/latest-data.csv"

# # Pull the latest target data (actual + historical)
# # Filter for MN location & for Flu ED visits pct in current season

actual <- getURL(latest_data_url) |>
  read_csv() |>
  dplyr::filter(location %in% my_locations,
                target == "Flu ED visits pct") |>
  mutate(target_end_date = as.Date(target_end_date))

message(paste0("Actual and historical data extracted for ", my_state, "."))
