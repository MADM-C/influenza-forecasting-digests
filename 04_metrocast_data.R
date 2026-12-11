# =====================================
#
#    METROCAST DATA EXTRACTION
#
# =====================================

# This script pulls the latest ensemble forecasts and actual data for each
# state and metro area location included in the Flu MetroCast Hub. Data are
# cleaned and then organized into a nested lest.

# ========================= 

# ----- Create list to store all location-specific forecasts, plots, etc. -----

blank_template <- list(
  ensemble = NULL,
  actual = NULL,
  details = NULL,
  plot = NULL,
  current_week = NULL,
  four_week = NULL,
  percentiles = NULL
)

location_list <- setNames(replicate(length(locations$location), blank_template, simplify = FALSE),
         locations$location)


# ----- Construct URLs for Ensemble & Actual Data -----

base_ensemble_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/main/model-output/epiENGAGE-ensemble_short/"
github_ensemble_url <- str_c(base_ensemble_url, reference_date,"-epiENGAGE-ensemble_short.parquet")

latest_data_url <- "https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/target-data/latest-data.csv"

# ----- Read in Full Data Files -----
ensemble_all <- read_parquet(github_ensemble_url) |>
  dplyr::filter(location %in% locations$location)

actual_all <- getURL(latest_data_url) |>
  read_csv() |>
  dplyr::filter(location %in% locations$location,
                target %in% c("Flu ED visits pct","Flu hosp admits")) |>
  mutate(target_end_date = as.Date(target_end_date)) |> 
  dplyr::filter(target_end_date >= season_start) |> filter(target_end_date < reference_date) # use this for creating old version

# read in RDS file with historical percentiles for location, mmwr week
historic_percentiles <- readRDS("00_historic_percentiles")

# ----- Other Values used in Loop -----
# task ids for summarizing ensemble data
task_ids <- c("reference_date","target_end_date", "location")
# pull prior week to check for available actual data
prior_week <- reference_date - 7

# ----- Loop through all locations and add ensemble + actual data -----

for (loc in names(location_list)) {
  
  # add in the location details (name, abbreviation)
  location_list[[loc]]$details <- locations |> 
    dplyr::filter(location == loc)
  
  # add in the percentiles for the location and current MMWR
  location_list[[loc]]$percentiles <- historic_percentiles |> 
    dplyr::filter(location == loc)
  
  # populate ensemble data & summarize for each location in location_list
  location_list[[loc]]$ensemble <- ensemble_all |>
    dplyr::filter(location == loc) |> 
    group_by(across(all_of(task_ids))) |>
    summarise(
      mean = mean(value, na.rm = TRUE),
      median = median(value, na.rm = TRUE),
      q025 = quantile(value, 0.025, na.rm = TRUE),
      q10 = quantile(value, 0.10, na.rm = TRUE),
      q25 = quantile(value, 0.25, na.rm = TRUE),
      q5 = quantile(value, 0.5, na.rm = TRUE),
      q75 = quantile(value, 0.75, na.rm = TRUE),
      q90 = quantile(value, 0.90, na.rm = TRUE),
      q975 = quantile(value, 0.975, na.rm = TRUE),
      .groups = "drop")
  
  # populate actual data for each location in location_list
  # check whether actual data is available for previous week, append df to
  # indicate when data is unavailable
  
  if (prior_week %in% actual_all$target_end_date[actual_all$location == loc]) {
    location_list[[loc]]$actual <- actual_all |> 
      dplyr::filter(location == loc)
  } else {
    
    missing_row <- data.frame(target_end_date = prior_week,
                              location = loc,
                              target = paste(ifelse(metric(loc) == "Influenza hospital admissions", 
                                                    "Flu hosp admits", "Flu ED visits pct")),
                              observation = NA)
    
    location_list[[loc]]$actual <- actual_all |> 
      dplyr::filter(location == loc) |> 
      rbind(missing_row)
    
  }
}

# remove full data files from environment
rm(ensemble_all, actual_all, historic_percentiles)
