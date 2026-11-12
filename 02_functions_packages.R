# ============================
#
#   LOAD FUNCTIONS, PACKAGES
#     AND LOCATION DATA
#
# ============================

# This script loads functions necessary for completing data extraction and
# data visualization for flu metrocast digests.

# ----- Load packages -----

if (!require("pacman")) install.packages("pacman")

library(pacman)

p_load("tidyverse", "htmltools", "RCurl", "janitor", "data.table",
       "qualtRics", "usethis", "arrow","httr2","jsonlite")

# ----- Load Location Data -----

locations <- getURL("https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/auxiliary-data/locations.csv") |>
  read_csv() |> 
  dplyr::filter(location_type %in% c("hsa_nci_id","nc_flu_region_id","ut_region_id")) |> 
  dplyr::select(location, state, state_abb, location_name, hsa_counties)

# ----- Functions to Clean Qualtrics Survey Data ----

clean_survey_cols <- function(survey_df, prefix, output_col) {
  
  # check that matching columns exist in the data frame
  matching_cols <- grep(paste0("^", prefix), names(survey_df), value = TRUE)
  
  if (length(matching_cols) == 0) {
    warning(paste("No columns found matching prefix:", prefix))
    return(.data)
  }
  
  survey_df <- survey_df |> 
    unite(
      col = !!output_col, 
      starts_with(prefix), 
      sep = ",", 
      remove = TRUE
    )
  
  survey_df[[output_col]] <- sapply(
        str_extract_all(survey_df[[output_col]], "\\b(?!NA\\b)[A-Za-z0-9\\s.-]+\\b"),
        function(x) {
          # remove trailing whitespace and empty string matches
          # separate with comma
          x <- str_trim(x)
          x <- x[x != ""]
          paste(x, collapse = ",")
        }

      )
  
  return(survey_df)
}


# ----- Convert list of names (states or metro areas) to kebab case -----

clean_kebab <- function(text) {
  text |> 
    str_to_lower() |>                     # Convert to lowercase
    str_replace_all("[^a-z0-9,]+", "-") |> # Replace punctuation/spaces (except commas) with hyphens
    str_replace_all("-+", "-") |>          # Collapse multiple hyphens into one
    str_replace_all("^-|-$", "")          # Trim leading or trailing hyphens
}

# ----- Format Date to Remove Leading Zeros -----

fmt_date <- function(date) {
  str_replace_all(format(date, "%m/%d/%Y"),"^0|(?<=/)0", "")
}

# ----- Functions for MetroCast Data Extraction -----

# Get reference date for current ensemble mean, based on current date

get_reference_date <- function(current_date) {
  
  current_week_day <- lubridate::wday(current_date, label = TRUE, abbr = FALSE) 
  
  # Check that current date is a Thursday or Friday
  
  if (current_week_day == "Thursday") {
    reference_date<- current_date + days(2)
  } else if (current_week_day == "Friday") {
    reference_date <- current_date + days(1)
  } else {
    stop("It's probably too early to pull the updated ensemble mean!")
  }
  return(reference_date)
}

# ----- Functions for Data Cleaning  -----

# Helper to pivot quantiles to wide format

pivot_ensemble <- function(df) {
  df |>
    dplyr::filter(
      target == "Flu ED visits pct",
      output_type == "quantile",
      output_type_id %in% c(0.10, 0.25, 0.5, 0.75, 0.025, 0.90, 0.975)
    ) |>
    mutate(
      reference_date  = as.Date(reference_date),
      target_end_date = as.Date(target_end_date),
      quantile_label  = paste0("q", gsub("\\.", "", sprintf("%.3f", output_type_id)))
    ) |>
    pivot_wider(
      id_cols     = c(reference_date, location, target_end_date),
      names_from  = quantile_label,
      values_from = value
    ) |>
    rename(q25 = q0250, q50 = q0500, q75 = q0750, q2.5 = q0025, q97.5 = q0975,
           q10 = q0100, q90 = q0900)
}

# Create historical season data aligned to current year
# For each location, shift past seasons to align with current season dates

# create_historical_seasons <- function(target_df, reference_date) {
#   current_season_year <- if (month(reference_date) >= 8) year(reference_date) else year(reference_date) - 1
#   
#   # Add season info to target data
#   target_with_season <- target_df |> 
#     mutate(
#       season_year = if_else(month(target_end_date) >= 8,
#                             year(target_end_date),
#                             year(target_end_date) - 1),
#       # Calculate days since Aug 1 of season year for alignment
#       season_start = as.Date(paste0(season_year, "-08-01")),
#       day_of_season = as.numeric(target_end_date - season_start)
#     )
#   
#   # Get past seasons (exclude current season)
#   past_seasons <- target_with_season |> 
#     dplyr::filter(season_year < current_season_year) |> 
#     mutate(
#       # Shift dates to align with current season
#       current_season_start = as.Date(paste0(current_season_year, "-08-01")),
#       aligned_date = current_season_start + day_of_season,
#       season_label = paste0(season_year, "/", (season_year + 1) %% 100)
#     )
#   
#   return(past_seasons)
# }

# ----- Functions for Plots -----

# Create a static plot to include in digests for each location

make_static_plot <- function(loc) {
  
  act_loc <- actual |> dplyr::filter(location == loc) |> mutate(observation = as.numeric(observation))
  # act_loc <- actual |> dplyr::filter(location == loc, target_end_date < reference_date) # USING FOR TESTING!!!!
  ens_loc <- ensemble_summary |> dplyr::filter(location == loc)
  loc_name <- my_locations |> dplyr::filter(location == loc) |> pull(location_name)
    
ggplot() +
  geom_ribbon(
    data = ens_loc,
    aes(
      x = target_end_date, ymin = q10, ymax = q90,
      group = reference_date, fill = "80% Prediction Interval"
    ),
    alpha = 0.12
  ) +
  geom_line(
    data = ens_loc,
    aes(
      x = target_end_date, y = median, 
      group = reference_date, color = "Forecasted Median"
    ),
    linewidth = 1
  ) +
  geom_point(
    data = ens_loc,
    aes(x = target_end_date, y = median,
        group = reference_date, color = "Forecasted Median"),
    size = 2.25
  )+
  geom_line(
    data = act_loc,
    aes(
      x = target_end_date, y = observation,
      group = 1, color = "Observed"
    ),
    linewidth = 1
  ) +
  geom_point(
    data = act_loc,
    aes(x = target_end_date, y = observation, color = "Observed"),
    size = 2.25
  ) + 
  scale_color_manual(NULL,
                     breaks = c("Observed", "Forecasted Median"),
                     values = c("Observed" = "#023743FF", "Forecasted Median" = "#D95F02")
  ) +
  scale_fill_manual(NULL,
                    values = c("80% Prediction Interval" = "#D95F02")
  ) +
  scale_x_date(
    limits = c(season_start, season_end),
    date_breaks = "1 month", date_labels = "%b %Y"
  ) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    title = paste(
      "Forecasts of Percentage of ED visits due to influenza in\n",
      loc_name, "as of", fmt_date(reference_date)),
    x = NULL,
    y = "Percentage of ED visits due to influenza"
  ) +
  theme_bw(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    legend.position = "top",
    panel.grid.minor = element_blank()
  )
}

# ----- Functions for MetroCast Hub Links ----

# Pull the link to the metrocast site for reference date and location

hub_forecast_link <- function(loc){ 
  
  # if location is uppercase, convert to lowercase
  
  if (grepl("^[[:upper:]]", loc)) {
    my_loc <- str_to_lower(loc)
  } else {
    my_loc <- loc
  }
  
  # MetroCast Hub Dashboard Link 2026 - 2027 (not available) -----
  
  link_to_hub <- str_c("https://reichlab.io/metrocast-dashboard/forecast.html?as_of=2026-05-23&interval=95%25&target_var=ILI+ED+visits+pct&xaxis_range=2025-08-01&xaxis_range=2026-07-01&yaxis_range=-0.025534476797291927&yaxis_range=11.61187023562091&model=epiENGAGE-ensemble_mean&location=nyc")
  
  # MetroCast Hub Dashboard Link 2025 - 2026 -----
  # link_to_hub <- str_c("https://reichlab.io/metrocast-dashboard/forecast.html?as_of=",reference_date,"&interval=80%25&target_var=Flu+ED+visits+pct&xaxis_range=2025-08-01&xaxis_range=2026-07-01&model=epiENGAGE-ensemble_mean&location=",str_to_lower(my_loc))

  return(link_to_hub)
  
}

# ----- Functions for Report Text -----

# Functions to pull the median percent of ED visits due to flu and the 80% prediction interval (aka range)

loc_current_week <- function(loc) {
  ens_loc <- ensemble_summary |> dplyr::filter(location == loc, target_end_date == reference_date)
  
  # 2025 - 2026
  # q50 <- round(ens_loc$q50, 2)
  
  # 2026 - 2027
  median <- round(ens_loc$median, 2)
  int_lower <- round(ens_loc$q10,2)
  int_upper <- round(ens_loc$q90,2)
  
  # 2025 - 2026
  # return(paste0(q50, "% ", "(80% Prediction Interval: ",int_lower,"-",int_upper,"%)"))
  
  # 2026 - 2027
  return(paste0(median, "% ", "(80% Prediction Interval: ",int_lower,"-",int_upper,"%)"))
}

# Function to pull the latest actual data (1 week prior to reference date)
loc_week_prior <- function(loc) {
  act_loc <- actual |> dplyr::filter(location == loc, target_end_date == (reference_date - 7)) |> 
    mutate(observation = as.numeric(observation))
  return(paste0(round(act_loc$observation, 2),"% (actual data on ", fmt_date(reference_date - 7),")"))
}

# Function to pull the predicted data (3 weeks after reference date)
loc_4wk_outlook <- function(loc) {
  ens_loc <- ensemble_summary |> dplyr::filter(location == loc, target_end_date == (reference_date + 21))
  # MetroCast 2025 - 2026
  # q50 <- round(ens_loc$q50, 2)
  
  # MetroCast 2026 - 2027
  median <- round(ens_loc$median, 2)
  int_lower <- round(ens_loc$q10, 2)
  int_upper <- round(ens_loc$q90, 2)
  
  # MetroCast 2025 - 2026, quantiles
  # return(paste0(q50,"% ", "(80% Prediction Interval: ", int_lower,"-",int_upper,"%)"," by the week ending ",fmt_date(reference_date + 21)))
  
  # MetroCast 2026 - 2027, sample
  return(paste0(median,"% ", "(80% Prediction Interval: ", int_lower,"-",int_upper,"%)"," by the week ending ",fmt_date(reference_date + 21)))
}

# Function to describe the data trend from 1 week prior to 3 weeks ahead
# Note: should implement some form of threshold for describing these changes - small percentages aren't always meaningfully different

descriptor <- function(loc) {
  act_loc <- actual |> dplyr::filter(location == loc, target_end_date == (reference_date - 7)) |> 
    mutate(observation = as.numeric(observation))
  ens_loc <- ensemble_summary |> dplyr::filter(location == loc, , target_end_date == (reference_date + 21))
  
  if (act_loc$observation > ens_loc$median) { 
    return("a decrease")
  } else if (act_loc$observation < ens_loc$median){ # 2026 - 2027
    return("a increase")
  } else {
    return("no change") 
  }
}

# Helper to check for missing prior week (actual) data in template

missing_actual_data <- function(loc) {
  
  actual_observation <- actual |> dplyr::filter(location == loc, target_end_date == (reference_date - 7)) |> pull(observation)
  
  if (actual_observation == "Data Not Available") {
    return(TRUE)
  } else {
    return(FALSE)
  }
  
}


