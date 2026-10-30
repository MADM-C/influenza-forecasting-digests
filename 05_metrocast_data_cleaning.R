# ==========================
#  --- Data Cleaning ---   #
# ==========================

# This script takes the data pulled by the metrocast_data_extraction.R script and
# cleans it so that it can be easily visualized and incorporated into a report

# ----- Source Scripts ----- 

source("04_metrocast_data_extraction.R")

# ----- Clean location_name in my_locations df -----

my_locations <- my_locations |> dplyr::mutate(location_name = stringr::str_replace_all(
                         string = location_name,
                         pattern = ",\\s*[A-Z]{2}.*",
                         replacement = ""))

# ----- Clean ensemble data -----

# for 25-26 flu season testing
ensemble_summary <- ensemble |>
  pivot_ensemble()

# task_ids <- c("reference_date","target_end_date", "location")
# 
# ensemble_summary <- ensemble |>
#   group_by(across(all_of(task_ids))) |> 
#   summarise(
#     mean = mean(value, na.rm = TRUE),
#     median = median(value, na.rm = TRUE),
#     q025 = quantile(value, 0.025, na.rm = TRUE),
#     q10 = quantile(value, 0.10, na.rm = TRUE),
#     q25 = quantile(value, 0.25, na.rm = TRUE),
#     q5 = quantile(value, 0.5, na.rm = TRUE),
#     q75 = quantile(value, 0.75, na.rm = TRUE),
#     q90 = quantile(value, 0.90, na.rm = TRUE),
#     q975 = quantile(value, 0.975, na.rm = TRUE),
#     .groups = "drop")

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
                target_end_date <= season_end)
