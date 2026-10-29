# ==========================
# - Functions & Packages - #
# ==========================

# This script loads functions necessary for completing data extraction and
# data visualization for flu metrocast digests.

# ----- Load packages -----

if (!require("pacman")) install.packages("pacman")

library(pacman)

p_load("tidyverse", "htmltools", "RCurl", "janitor", "data.table",
       "qualtRics", "usethis")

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

# Create clean labels for locations

create_label_location <- function(df) {
  df |> 
    mutate(location_label = stringr::str_to_title(location),
           location_label = if_else(stringr::str_detect(location_label, "St-") == TRUE,
                                    stringr::str_replace_all(location_label, pattern = "-", replacement = ". "),
                                    stringr::str_replace_all(location_label, pattern = "-", replacement = " ")),
           location_label = if_else(location_label != my_state, 
                                    paste(location_label, "HSA"),
                                    paste(location_label)))
  
}

# Helper to pivot quantiles to wide format

pivot_ensemble <- function(df) {
  df |> 
    filter(
      target == "Flu ED visits pct",
      output_type == "quantile",
      output_type_id %in% c(0.25, 0.5, 0.75, 0.025, 0.975)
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
    rename(q25 = q0250, q50 = q0500, q75 = q0750, q2.5 = q0025, q97.5 = q0975)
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
#     filter(season_year < current_season_year) |> 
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

# for loc in location_labels

make_static_plot <- function(loc) { # add option for if the user selected metro areas to display?
  
  #act_loc <- actual |> filter(location_label == loc)
  act_loc <- actual |> filter(location_label == loc, target_end_date < reference_date) # USING FOR TESTING!!!!
  ens_loc <- ensemble_wide |> filter(location_label == loc)

ggplot() +
  geom_ribbon(
    data = ens_loc,
    aes(
      x = target_end_date, ymin = q25, ymax = q75,
      group = reference_date, fill = "50% Interval"
    ),
    alpha = 0.12
  ) +
  geom_line(
    data = ens_loc,
    aes(
      x = target_end_date, y = q50,
      group = reference_date, color = "Ensemble Median"
    ),
    linewidth = 0.65
  ) +
  geom_point(
    data = ens_loc,
    aes(x = target_end_date, y = q50,
        group = reference_date, color = "Ensemble Median")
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
    size = 1.8
  ) +
  scale_color_manual(NULL,
                     breaks = c("Observed", "Ensemble Median"),
                     values = c("Observed" = "#023743FF", "Ensemble Median" = "steelblue")
  ) +
  scale_fill_manual(NULL,
                    values = c("50% Interval" = "steelblue")
  ) +
  scale_x_date(
    limits = c(season_start, season_end),
    date_breaks = "1 month", date_labels = "%b %Y"
  ) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    title = paste(
      "Forecasts of Percentage of ED visits due to influenza in", loc, "as of", format(reference_date, "%m/%d/%Y")),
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

# function to create plot for metro area only

make_static_metro_plot <- function(loc) { # add option for if the user selected metro areas to display?
  
  #act_loc <- actual |> filter(location_label == loc)
  act_loc <- actual |> filter(location_label == loc, target_end_date < reference_date) # USING FOR TESTING!!!!
  ens_loc <- ensemble_wide |> filter(location_label == loc)
  
  ggplot() +
    geom_ribbon(
      data = ens_loc,
      aes(
        x = target_end_date, ymin = q25, ymax = q75,
        group = reference_date, fill = "50% Interval"
      ),
      alpha = 0.12
    ) +
    geom_line(
      data = ens_loc,
      aes(
        x = target_end_date, y = q50,
        group = reference_date, color = "Ensemble Median"
      ),
      linewidth = 0.65
    ) +
    geom_point(
      data = ens_loc,
      aes(x = target_end_date, y = q50,
          group = reference_date, color = "Ensemble Median")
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
      size = 1.8
    ) +
    scale_color_manual(NULL,
                       breaks = c("Observed", "Ensemble Median"),
                       values = c("Observed" = "#023743FF", "Ensemble Median" = "steelblue")
    ) +
    scale_fill_manual(NULL,
                      values = c("50% Interval" = "steelblue")
    ) +
    scale_x_date(
      limits = c(season_start, season_end),
      date_breaks = "1 month", date_labels = "%b %Y"
    ) +
    scale_y_continuous(labels = scales::label_number(suffix = "%")) +
    labs(
      title = paste(loc, "as of", format(reference_date, "%m/%d/%Y")),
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
  link_to_hub <- str_c("https://reichlab.io/metrocast-dashboard/forecast.html?as_of=",reference_date,"&interval=50%25&target_var=Flu+ED+visits+pct&xaxis_range=2025-08-01&xaxis_range=2026-07-01&model=epiENGAGE-ensemble_mean&location=",str_to_lower(my_loc))

  return(link_to_hub)
  
}

# ----- Functions for Report Text -----

# Functions to pull the median percent of ED visits due to flu and the 50% prediction interval (aka range)

loc_current_week <- function(loc) {
  ens_loc <- ensemble_wide |> filter(location_label == loc, target_end_date == reference_date)
  median <- round(ens_loc$q50, 2)
  range_lower <- round(ens_loc$q25,2)
  range_upper <- round(ens_loc$q75,2)
  return(paste0(median, " % ", "(range: ",range_lower,"-",range_upper,"%)"))
}

# Function to pull the latest actual data (1 week prior to reference date)
loc_week_prior <- function(loc) {
  act_loc <- actual |> filter(location_label == loc, , target_end_date == (reference_date - 7))
  return(paste0(round(act_loc$observation, 2),"% (actual data on ", format(reference_date - 7, "%m/%d/%Y"),")"))
}

# Function to pull the predicted data (3 weeks after reference date)
loc_4wk_outlook <- function(loc) {
  ens_loc <- ensemble_wide |> filter(location_label == loc, , target_end_date == (reference_date + 21))
  
  median <- round(ens_loc$q50, 2)
  range_lower <- round(ens_loc$q25, 2)
  range_upper <- round(ens_loc$q75, 2)
  
  return(paste0(median," % ", "(range: ", range_lower,"-",range_upper,"%)"," by ",format(reference_date + 21, "%m/%d/%Y")))
}

# Function to describe the data trend from 1 week prior to 3 weeks ahead
# Note: should implement some form of threshold for describing these changes - small percentages aren't always meaningfully different

descriptor <- function(loc) {
  act_loc <- actual |> filter(location_label == loc, , target_end_date == (reference_date - 7))
  ens_loc <- ensemble_wide |> filter(location_label == loc, , target_end_date == (reference_date + 21))
  
  if (act_loc$observation > ens_loc$q50){
    return("a decrease")
  } else if (act_loc$observation < ens_loc$q50){
    return("a increase")
  } else {
    return("no change") # don't know if this is necessarily the best thing to say
  }
}

