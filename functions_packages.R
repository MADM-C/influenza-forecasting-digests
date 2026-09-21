# ==========================
# - Functions & Packages - #
# ==========================

# This script loads functions necessary for completing data extraction and
# data visualization for flu metrocast digests

# ----- Load packages -----

library(tidyverse)
library(plotly)
library(htmltools)
library(RCurl)

# ----- Functions for Data Extraction -----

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
  act_loc <- actual |> filter(location_label == loc, , target_end_date < reference_date) # USING FOR TESTING!!!!
  ens_loc <- ensemble_wide |> filter(location_label == loc)

act_loc <- act_loc |>
  mutate(tooltip = paste0(
    "<b>Week ending: ", format(target_end_date, "%b %d, %Y"), "</b><br>",
    "Observed: ", round(observation, 2), "%"
  ))

ens_loc <- ens_loc |>
  mutate(tooltip = paste0(
    "<b>Week ending: ", format(target_end_date, "%b %d, %Y"), "</b><br>",
    "Forecast issued: ", format(reference_date, "%b %d, %Y"), "<br>",
    "Median: ", round(q50, 2), "%<br>",
    "95% Interval: [", round(q2.5, 2), "%, ", round(q97.5, 2), "%]"
  ))

ggplot() +
  geom_ribbon(
    data = ens_loc,
    aes(
      x = target_end_date, ymin = q2.5, ymax = q97.5,
      group = reference_date, fill = "95% Interval", text = tooltip
    ),
    alpha = 0.12
  ) +
  geom_line(
    data = ens_loc,
    aes(
      x = target_end_date, y = q50,
      group = reference_date, color = "Ensemble Median", text = tooltip
    ),
    linewidth = 0.65
  ) +
  geom_point(
    data = ens_loc,
    aes(x = target_end_date, y = q50,
        group = reference_date, color = "Ensemble Median", text = tooltip)
  )+
  geom_line(
    data = act_loc,
    aes(
      x = target_end_date, y = observation,
      group = 1, color = "Observed", text = tooltip
    ),
    linewidth = 1
  ) +
  geom_point(
    data = act_loc,
    aes(x = target_end_date, y = observation, color = "Observed", text = tooltip),
    size = 1.8
  ) +
  scale_color_manual(NULL,
                     breaks = c("Observed", "Ensemble Median"),
                     values = c("Observed" = "#023743FF", "Ensemble Median" = "steelblue")
  ) +
  scale_fill_manual(NULL,
                    values = c("95% Interval" = "steelblue")
  ) +
  scale_x_date(
    limits = c(season_start, season_end),
    date_breaks = "1 month", date_labels = "%b %Y"
  ) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    title = paste(
      "Forecasts of Percentage of ED visits due to influenza in", loc, "as of", current_date),
    x = NULL,
    y = "Percentage of ED visits due to influenza"
  ) +
  theme_bw(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    panel.grid.minor = element_blank()
  )
}

# fix formatting for ggplotly legend

format_legend_overlap <- function(my_plot) {
  for (i in 1:length(my_plot$x$data)) {
    if (!is.null(my_plot$x$data[[i]]$name)) {
      # Removes leading "(" and trailing ",1)" or ",1"
      my_plot$x$data[[i]]$name <- gsub("^\\(|,\\d+\\)$", "", my_plot$x$data[[i]]$name)
    }
  }
  return(my_plot)
}

