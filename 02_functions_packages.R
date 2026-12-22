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
       "qualtRics", "usethis", "arrow","httr2","jsonlite","MMWRweek","gert")

# ----- Load Location Data -----

locations <- getURL("https://raw.githubusercontent.com/reichlab/flu-metrocast/refs/heads/main/auxiliary-data/locations.csv") |>
  read_csv() |> 
  dplyr::select(location, state, state_abb, location_name, hsa_counties, population)

# clean location names

locations$location_name_mod <- stringr::str_to_title(locations$location)

locations$location_name_mod <- if_else(stringr::str_detect(locations$location_name_mod, "St-") == TRUE,
                           stringr::str_replace_all(locations$location_name_mod, pattern = "-", replacement = ". "),
                           stringr::str_replace_all(locations$location_name_mod, pattern = "-", replacement = " "))

locations <- locations |> 
  dplyr::mutate(location_name_mod = case_when(
    !location %in% c("nenc","senc","fay-area","rtp-area","wnc","clt-area","portland-or")~paste0(location_name_mod),
    location == "nenc"~"Northeastern",
    location == "senc"~"Southeastern",
    location == "fay-area"~"Fayetteville Area",
    location == "rtp-area"~"Research Triangle Park Area",
    location == "wnc"~"Western",
    location == "clt-area"~"Charlotte Area",
    location == "portland-or"~"Portland"
    
  ))
  
# ====================================================
# Functions for Qualtrics Survey Data
# ====================================================

# ----- Collapse Location Columns -----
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

# ----- Clean Location Names -----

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

# ====================================================
# Functions for MetroCast Hub Data
# ====================================================

# ----- Get MetroCast Hub reference date (Saturday) -----

get_reference_date <- function(current_date) {
  
  current_week_day <- lubridate::wday(current_date, label = TRUE, abbr = FALSE) 
  
  # Check that current date is a Thursday or Friday
  
  if (current_week_day == "Thursday") {
    reference_date<- current_date + days(2)
  } else if (current_week_day == "Friday") {
    reference_date <- current_date + days(1)
  } else {
    stop("Updated ensemble mean unavailable")
  }
  return(reference_date)
}

# ----- Pull Surveillance Metric Type -----
# CA = Influenza hospital admissions
# All Others = Percentage of ED visits due to influenza

metric <- function(loc) {
  
  if (loc %in% c("california","bay-area","central-california","greater-sierra-sacramento",
                 "los-angeles","rural-north","southern-california")) {
    metric <- "Influenza hospital admissions"
  } else {
    metric <- "Percentage of ED Visits Due to Influenza"
  }
  return(metric)
}

# ----- Define Y axis Limits for Plots -----

y_limit <- function(loc) {
  
 if(any(location_list[[loc]]$ensemble$q75 > 10)) {
   
   ymax <- ceiling(max(location_list[[loc]]$ensemble$q75))
 }
  
  else {
    ymax <- 10
  }
  
  return(ymax)

}

# ----- Create Forecast Plot w/Prediction Interval -----

make_static_plot <- function(loc) {
    
ggplot() +
  geom_ribbon(
    data = location_list[[loc]]$ensemble,
    aes(
      x = target_end_date, ymin = q25, ymax = q75,
      group = reference_date, fill = "Range (50% Interval)"
    ),
    alpha = 0.12
  ) +
  geom_line(
    data = location_list[[loc]]$ensemble,
    aes(
      x = target_end_date, y = median, 
      group = reference_date, color = "Forecasted Median"
    ),
    linewidth = 1
  ) +
  geom_point(
    data = location_list[[loc]]$ensemble,
    aes(x = target_end_date, y = median,
        group = reference_date, color = "Forecasted Median"),
    size = 2.25
  )+
  geom_line(
    data = location_list[[loc]]$actual,
    aes(
      x = target_end_date, y = observation,
      group = 1, color = "Observed"
    ),
    linewidth = 1
  ) +
  geom_point(
    data = location_list[[loc]]$actual ,
    aes(x = target_end_date, y = observation, color = "Observed"),
    size = 2.25
  ) + 
  scale_color_manual(NULL,
                     breaks = c("Observed", "Forecasted Median"),
                     values = c("Observed" = "#023743FF", "Forecasted Median" = "#D95F02")
  ) +
  scale_fill_manual(NULL,
                    values = c("Range (50% Interval)" = "#D95F02")
  ) +
  scale_x_date(
    limits = c(season_start, as.Date("2027/04/30")),
    date_breaks = "1 month", date_labels = "%b %Y"
  ) +
  scale_y_continuous(labels = ifelse(metric(loc) == "Influenza hospital admissions",
                                     scales::label_number(big.mark = ","),
                                     scales::label_number(suffix = "%")),
                     limits = c(0, y_limit(loc))) +
  labs(
    title = paste(
      "Forecasted", metric(loc),"in\n",
      location_list[[loc]]$details$location_name_mod, "as of", fmt_date(reference_date)),
    x = NULL,
    y = paste("Forecasted",metric(loc))
  ) +
  theme_bw(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    plot.title = element_text(hjust = 0.5),
    legend.position = "top",
    panel.grid.minor = element_blank()
  )
}

# ----- Pull link to MetroCast dashboard for current reference date/location -----

hub_forecast_link <- function(loc){ 
  
  # if location is uppercase, convert to lowercase
  
  if (grepl("^[[:upper:]]", loc)) {
    my_loc <- str_to_lower(loc)
  } else {
    my_loc <- loc
  }
  
  # RespiLens Dashboard Link -----
  
  # construct location path (abbreviation + metro)
  
  state_abb <- locations[locations$location == loc,]$state_abb
  
  if(str_to_upper(loc) == locations[locations$location == loc,]$state) {
    
    loc_path <- str_c(state_abb,"?dates=")
    
  } else {
    
    loc_path <- str_c(state_abb,"_",my_loc,"?dates=")
    
  }
  
  link_to_hub <- str_c("https://www.respilens.com/forecasts/flu-metrocast/",loc_path,reference_date)
  
  # MetroCast Hub Dashboard Link 2026 - 2027 (not yet available) -----
  
  # link_to_hub <- str_c("https://reichlab.io/metrocast-dashboard/forecast.html?as_of=2026-05-23&interval=95%25&target_var=ILI+ED+visits+pct&xaxis_range=2025-08-01&xaxis_range=2026-07-01&yaxis_range=-0.025534476797291927&yaxis_range=11.61187023562091&model=epiENGAGE-ensemble_mean&location=nyc")
  
  # MetroCast Hub Dashboard Link 2025 - 2026 -----
  # link_to_hub <- str_c("https://reichlab.io/metrocast-dashboard/forecast.html?as_of=",reference_date,"&interval=80%25&target_var=Flu+ED+visits+pct&xaxis_range=2025-08-01&xaxis_range=2026-07-01&model=epiENGAGE-ensemble_mean&location=",str_to_lower(my_loc))

  return(link_to_hub)
  
}

# ====================================================
# Functions for Digest Content
# ====================================================

# ----- Format Current Week Median & Prediction Interval for Text -----

loc_current_week <- function(loc) {
  
  ens_loc <- location_list[[loc]]$ensemble |> dplyr::filter(target_end_date == reference_date)
  
  if (metric(loc) == "Influenza hospital admissions") {
    
    # round forecasted hospital admits to nearest whole number (California)
    median <- round(ens_loc$median, 0)
    int_lower <- round(ens_loc$q25, 0)
    int_upper <- round(ens_loc$q75, 0)
    
    return(paste0(median," (range*: ",int_lower," - ",int_upper,")"))
  } else {
    
    median <- sprintf("%.1f", round(ens_loc$median, 1))
    int_lower <- sprintf("%.1f", round(ens_loc$q25, 1))
    int_upper <- sprintf("%.1f", round(ens_loc$q75, 1))
    
    return(paste0(median, "% ", "(range: ",int_lower," - ",int_upper,"%)")) 
  }
}

# ----- Flu Activity -----

flu_activity <- function(loc, time_horizon) {
  if (metric(loc) == "Influenza hospital admissions") {
    return("TBD")
  }
  
  target_date <- if (time_horizon == "current") reference_date else reference_date + 21
  
  ens_median <- location_list[[loc]]$ensemble |>
    dplyr::filter(target_end_date == target_date) |>
    dplyr::pull(median)
  
  pct <- location_list[[loc]]$percentiles
  
  # map values to threshold bins
  levels <- c("low", "moderate", "high")
  levels[findInterval(ens_median, c(pct$q50, pct$q90)) + 1]
}

# ------ Flu activity Color -----

flu_activity_color <- function(flu_activity) {
  colors <- c(
    "low" = "darkgreen",
    "moderate" = "#D95F02",
    "high" = "darkred"
  )
  
  unname(colors[flu_activity])
}

# ---- Historic Median for Location, Week -----

pull_historic_median <- function(loc, time_horizon) {
  if (metric(loc) == "Influenza hospital admissions") {
    return("TBD")
  }
  
  target_date <- if (time_horizon == "current") reference_date else reference_date + 21
  median <- location_list[[loc]]$percentiles$q50
  return(round(median, 2))
  
}

# ----- Check for Missing Actual Data for Prior Week -----

missing_actual_data <- function(loc) {
  
  actual_observation <- location_list[[loc]]$actual |> dplyr::filter(target_end_date == (reference_date - 7)) |> pull(observation)
  
  if (is.na(actual_observation)) {
    return(TRUE)
  } else {
    return(FALSE)
  }
  
}

# ----- Format Actual Data from Prior Week ----- 

loc_week_prior <- function(loc) {
  
  if (metric(loc) == "Influenza hospital admissions") {
    # hosp admits have forecasts for -1 week so the latest actual data is -2 weeks
    act_loc <- location_list[[loc]]$actual |> 
      dplyr::filter(target_end_date == (reference_date - 14)) |> 
      mutate(observation = as.numeric(observation))
    
    return(paste0(round(act_loc$observation, 2)," on ", fmt_date(reference_date - 14))) 
    
  } else {
    
    act_loc <- location_list[[loc]]$actual |> 
      dplyr::filter(target_end_date == (reference_date - 7)) |> 
      mutate(observation = as.numeric(observation))
    
    return(paste0(round(act_loc$observation, 2),"% on ", fmt_date(reference_date - 7))) 
  }
}

# ----- Format 4-week Forecast Outlook -----

loc_4wk_outlook <- function(loc) {
  
  ens_loc <- location_list[[loc]]$ensemble |> dplyr::filter(target_end_date == (reference_date + 21))

  if (metric(loc) == "Influenza hospital admissions") {
    
    # round forecasted hospital admits to the nearest whole number
    median <- round(ens_loc$median, 0)
    int_lower <- round(ens_loc$q25, 0)
    int_upper <- round(ens_loc$q75, 0)
  
    return(paste0(median, " (range*: ", int_lower," - ",int_upper,")"))
    
  } else {
    median <- sprintf("%.1f", round(ens_loc$median, 1))
    int_lower <- sprintf("%.1f", round(ens_loc$q25, 1))
    int_upper <- sprintf("%.1f", round(ens_loc$q75, 1))
    
    return(paste0(median,"% ", "(range: ", int_lower," - ",int_upper,"%)"))
  }
}

# ----- Determine & Format Trajectory Description -----

descriptor <- function(loc) {
  
  ens_loc <- location_list[[loc]]$ensemble |>  dplyr::filter(target_end_date == (reference_date + 21))
  
  if (metric(loc) == "Influenza hospital admissions") {
    
    act_loc <- location_list[[loc]]$actual |> 
      dplyr::filter(target_end_date == (reference_date - 14)) |> 
      mutate(observation = as.numeric(observation))
    
    if (is.na(act_loc$observation) | nrow(ens_loc) == 0){
      return(NA)
    } else {
      
      if (act_loc$observation > ens_loc$median) { 
        return('<strong style = "color: darkgreen;">decrease</strong>')
      } else if (act_loc$observation < ens_loc$median) { 
        return('<strong style = "color: darkred;">increase</strong>')
      } else {
        return(paste0("remain ",'<strong style = "color: black;">relatively stable</strong>')) 
        }
      }
    } else {
    
    act_loc <- location_list[[loc]]$actual |> 
      dplyr::filter(target_end_date == (reference_date - 7)) |> 
      mutate(observation = as.numeric(observation))
    
    if (is.na(act_loc$observation) | nrow(ens_loc) == 0){
      return(NA)
    } else {
      if ((act_loc$observation - ens_loc$median) > 1) { 
        return(paste0('<strong style = "color: darkgreen;">decrease</strong>'))
      } else if ((act_loc$observation - ens_loc$median) < -1) { 
        return(paste0('<strong style = "color: darkred;">increase</strong>'))
      } else {
        return(paste0("remain ",'<strong style = "color: black;">relatively stable</strong>')) 
      }
    }
  }
}

# ====================================================
# Functions for Historical Data & Flu activity
# Classification
# ====================================================

create_historical_seasons <- function(target_df, reference_date) {
  current_season_year <- if (month(reference_date) >= 8) year(reference_date) else year(reference_date) - 1
  
  # Add season info to target data
  target_with_season <- target_df |>
    mutate(
      season_year = if_else(month(target_end_date) >= 8,
                            year(target_end_date),
                            year(target_end_date) - 1),
      # Calculate days since Aug 1 of season year for alignment
      season_start = as.Date(paste0(season_year, "-08-01")),
      day_of_season = as.numeric(target_end_date - season_start)
    )
  
  # Get past seasons (exclude current season)
  past_seasons <- target_with_season |>
    dplyr::filter(season_year < current_season_year) |>
    mutate(
      # Shift dates to align with current season
      current_season_start = as.Date(paste0(current_season_year, "-08-01")),
      aligned_date = current_season_start + day_of_season,
      season_label = paste0(season_year, "/", (season_year + 1) %% 100),
      mmwr_week = MMWRweek(target_end_date)$MMWRweek
    )
  
  return(past_seasons)
}

