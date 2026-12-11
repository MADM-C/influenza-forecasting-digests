# ============================
#
#  FLU BURDEN CLASSIFICATION
#
# ============================

# This script calculates percentile thresholds for classifying location
# specific flu burden based on the past 4 flu seasons during the same
# epidemiological week.

# Analysis excludes California due to limited data availability

source("02_functions_packages.R")

# load additional packages

p_load("gt")

# ----- Set Season/Date Information -----

# Update Dates for File Pulls
current_date <- as.Date("2026/11/06")#Sys.Date()
reference_date <- get_reference_date(current_date)
current_mmwr <- MMWRweek(reference_date)$MMWRweek
season_start <- as.Date("2026/10/01")
season_end   <- as.Date("2027/06/30")

# ----- Pull Raw Historical Data  -----

latest_data_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/target-data/latest-data.csv"

historical_data <- getURL(latest_data_url) |>
  read_csv() |>
  dplyr::filter(location %in% locations$location,
                target %in% c("Flu ED visits pct")) |>
  mutate(target_end_date = as.Date(target_end_date)) |> 
  # select only the past 4 seasons
  dplyr::filter(target_end_date >= as.Date("2022/08/01"),
                month(target_end_date) %in% c(10,11,12,1,2,3,4,5,6))

# ----- Format Historical Data -----

current_season_year <- if (month(reference_date) >= 8) year(reference_date) else year(reference_date) - 1

cat(sprintf("Current season: %d/%d\n", current_season_year, current_season_year + 1))

historical_data <- create_historical_seasons(historical_data, reference_date)

n_historical_seasons <- n_distinct(historical_data$season_year)

cat(sprintf("Historical seasons available: %d\n", n_historical_seasons))

# ----- Calculate Percentiles for Location, MMWR -----

# Calculate historic percentiles for % of ED visits due to flu over past 4 seasons

historic_percentiles <- historical_data |>
  group_by(location) |>
  summarise(
    q90 = quantile(observation, 0.90, na.rm = TRUE),
    q50 = quantile(observation, 0.50, na.rm = TRUE),
    .groups = "drop"
  )
  
  # save RDS with historic percentiles for each week/location combination
  saveRDS(historic_percentiles, file = "00_historic_percentiles")
  