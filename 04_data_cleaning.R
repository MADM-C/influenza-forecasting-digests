# ==========================
#  --- Data Cleaning ---   #
# ==========================

# This script takes the data pulled by the metrocast_data_extraction.R script and
# cleans it so that it can be easily visualized and incorporated into a report

# ----- Source Scripts ----- 

source("03_metrocast_data_extraction.R")

# ----- Create object with all location labels -----

# Format location labels for selected state
location_labels <- stringr::str_to_title(my_locations)

location_labels <- if_else(stringr::str_detect(location_labels, "St-") == TRUE,
                           stringr::str_replace_all(location_labels, pattern = "-", replacement = ". "),
                           stringr::str_replace_all(location_labels, pattern = "-", replacement = " "))

location_labels <- if_else(location_labels != my_state, 
                           paste(location_labels, "HSA"),
                           paste(location_labels))

# ----- Clean ensemble data -----
ensemble_wide <- ensemble |> 
  pivot_ensemble() |> # pivot quantiles
  create_label_location() # clean location labels

# ----- Clean historical data -----

# Determine current season year (season runs roughly Aug-Jul, use ref_date to determine)
# current_season_year <- if (month(reference_date) >= 8) year(reference_date) else year(reference_date) - 1
# 
# cat(sprintf("Current season: %d/%d\n", current_season_year, current_season_year + 1))
# 
# historical_data <- create_historical_seasons(actual, reference_date)
# 
# n_historical_seasons <- n_distinct(historical_data$season_year)
# 
# cat(sprintf("Historical seasons available: %d\n", n_historical_seasons))

# ----- Clean data for just current season -----

actual <- actual |> 
  dplyr::filter(target_end_date >= season_start,
                target_end_date <= season_end) |> 
  create_label_location()
