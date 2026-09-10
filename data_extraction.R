# ==========================
# ---- Data Wrangling ---- #
# ==========================

# This script pulls the latest ensemble forecasts from Flu MetroCast Hub for
# the U.S. state of your choice (e.g., Minnesota) and that state's
# metropolitan areas (e.g., Minneapolis, St. Paul, St. Cloud, Rochester, Duluth).

# This script cleans the data and loads relevant packages and any other data
# needed for the digests.

# ===== Modify Inputs ===== 

# State Selection
my_state <- "Minnesota"

# Update Date for File Pulls
current_date <- as.Date("2026/05/21")#Sys.Date()

# Set flu season start and end dates
# Note: no forecasts exist before 2025-11-22 — hub season had not started.
season_start <- as.Date("2025/10/01")
season_end   <- as.Date("2026/05/31")

# ========================= 

# ----- Pull Location Information -----

# Read in list of locations included in metrocast forecasts
my_locations <- getURL("https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/auxiliary-data/locations.csv") %>% 
  read_csv() %>% 
  dplyr::filter(state == my_state) %>% 
  pull(location)

# Format location labels for selected state
location_labels <- stringr::str_to_title(my_locations)

location_labels <- if_else(stringr::str_detect(location_labels, "St-") == TRUE,
                           stringr::str_replace_all(location_labels, pattern = "-", replacement = ". "),
                           stringr::str_replace_all(location_labels, pattern = "-", replacement = " "))

location_labels <- if_else(location_labels != my_state, 
                           paste(location_labels, "HSA"),
                           paste(location_labels))

# ----- Pull Forecast Ensemble -----

# base URL for ensemble forecast on metrocast github
base_ensemble_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/model-output/epiENGAGE-ensemble_mean/"

# final github_ensemble_url with date
github_ensemble_url <- str_c(base_ensemble_url,saturday_date(current_date),"-epiENGAGE-ensemble_mean.csv")

# Pull the latest ensemble forecast
ensemble <- getURL(github_ensemble_url) %>%
  read_csv() %>% 
  dplyr::filter(location %in% my_locations)

# ----- Pull Actual/Latest Data -----

# URL for latest data on metrocast github

latest_data_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/target-data/latest-data.csv"

# Pull the latest target data
# Filter for MN location & for Flu ED visits pct in current season

actual <- getURL(latest_data_url) %>% 
  read_csv() %>% 
  dplyr::filter(location %in% my_locations,
                target == "Flu ED visits pct",
                target_end_date >= season_start,
                target_end_date <= season_end) %>% 
  mutate(target_end_date = as.Date(target_end_date))




  

















