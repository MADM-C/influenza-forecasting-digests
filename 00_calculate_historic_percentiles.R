# ============================
#
#  FLU BURDEN CLASSIFICATION
#
# ============================

# This script calculates percentile thresholds for classifying location
# specific flu burden based on the past 5 flu seasons during the same
# epidemiological week.

# Analysis excludes California due to limited data availability

source("02_functions_packages.R")

# ----- Set Season/Date Information -----

# Update Date for File Pulls
current_date <- as.Date("2026/11/06")#Sys.Date()
reference_date <- get_reference_date(current_date)
current_mmwr <- MMWRweek(reference_date)$MMWRweek


# ----- Pull Raw Historical Data  -----

historical_data <- getURL(latest_data_url) |>
  read_csv() |>
  dplyr::filter(location %in% locations$location,
                target %in% c("Flu ED visits pct")) |>
  mutate(target_end_date = as.Date(target_end_date)) |> 
  # select only the past 5 seasons
  dplyr::filter(target_end_date >= as.Date("2021/08/01"))

# ----- Format Historical Data -----

current_season_year <- if (month(reference_date) >= 8) year(reference_date) else year(reference_date) - 1

cat(sprintf("Current season: %d/%d\n", current_season_year, current_season_year + 1))

historical_data <- create_historical_seasons(historical_data, reference_date)

n_historical_seasons <- n_distinct(historical_data$season_year)

cat(sprintf("Historical seasons available: %d\n", n_historical_seasons))

# ----- Percentiles for Location, MMWR -----

# 3 week rolling for the current week +/- 1 week
historic_percentiles<- historical_data |>
  # Determine max week per location/season (usually 52, occasionally 53)
  group_by(location) |>
  mutate(max_week = max(mmwr_week, na.rm = TRUE)) |>
  ungroup() |>
  # Duplicate each observation across -1, 0, and +1 week offsets
  crossing(offset = -1:1) |>
  mutate(
    target_week = ((mmwr_week - 1 + offset) %% max_week) + 1
  ) |> 
  group_by(location, mmwr_week = target_week) |>
  summarise(
    q90 = quantile(observation, 0.90, na.rm = TRUE),
    q50 = quantile(observation, 0.50, na.rm = TRUE),
    .groups = "drop"
  )
  
  saveRDS(historic_percentiles, file = "00_historic_percentiles")
