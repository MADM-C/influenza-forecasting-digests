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
  # dplyr::filter(location_type %in% c("hsa_nci_id","nc_flu_region_id","ut_region_id")) |> 
  dplyr::select(location, state, state_abb, location_name, hsa_counties)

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
  

# ----- Functions to Clean Qualtrics Survey Data -----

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

# ----- Pull Surveillance Metric Type -----
# CA = Influenza hospital admissions
# All Others = Percentage of ED visits due to influenza

metric <- function(loc) {
  
  if (loc %in% c("california","bay-area","central-california","greater-sierra-sacramento",
                 "los-angeles","rural-north","southern-california")) {
    metric <- "Influenza hospital admissions"
  } else {
    metric <- "Percentage of ED visits due to influenza"
  }
  return(metric)
}

# ----- Functions for Plots -----

# Create a static plot to include in digests for each location

make_static_plot <- function(loc) {
    
ggplot() +
  geom_ribbon(
    data = location_list[[loc]]$ensemble,
    aes(
      x = target_end_date, ymin = q10, ymax = q90,
      group = reference_date, fill = "80% Prediction Interval"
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
                    values = c("80% Prediction Interval" = "#D95F02")
  ) +
  scale_x_date(
    limits = c(season_start, season_end),
    date_breaks = "1 month", date_labels = "%b %Y"
  ) +
  scale_y_continuous(labels = scales::label_number(suffix = "%")) +
  labs(
    title = paste(
      "Forecasts of ", metric(loc),"in\n",
      location_list[[loc]]$details$location_name_mod, "as of", fmt_date(reference_date)),
    x = NULL,
    y = metric(loc)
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
  
  ens_loc <- location_list[[loc]]$ensemble |> dplyr::filter(target_end_date == reference_date)

  median <- round(ens_loc$median, 2)
  int_lower <- round(ens_loc$q10,2)
  int_upper <- round(ens_loc$q90,2)
  
  if (metric(loc) == "Influenza hospital admissions") {
    return(paste0(median," (80% Prediction Interval: ",int_lower,"-",int_upper,")"))
  } else {
    return(paste0(median, "% ", "(80% Prediction Interval: ",int_lower,"-",int_upper,"%)")) 
  }
}

# Function to pull the latest actual data (1 week prior to reference date)
loc_week_prior <- function(loc) {
  
  act_loc <- location_list[[loc]]$actual |> 
    dplyr::filter(target_end_date == (reference_date - 7)) |> 
    mutate(observation = as.numeric(observation))
  
  if (metric(loc) == "Influenza hospital admissions") {
    return(paste0(round(act_loc$observation, 2)," (actual data on ", fmt_date(reference_date - 7),")")) 
  } else {
    return(paste0(round(act_loc$observation, 2),"% (actual data on ", fmt_date(reference_date - 7),")")) 
  }
}

# Function to pull the predicted data (3 weeks after reference date)
loc_4wk_outlook <- function(loc) {
  
  ens_loc <- location_list[[loc]]$ensemble |> dplyr::filter(target_end_date == (reference_date + 21))

  median <- round(ens_loc$median, 2)
  int_lower <- round(ens_loc$q10, 2)
  int_upper <- round(ens_loc$q90, 2)
  
  if (metric(loc) == "Influenza hospital admissions") {
    return(paste0(median, " (80% Prediction Interval: ", int_lower,"-",int_upper,")"," by the week ending ",fmt_date(reference_date + 21)))
  } else {
    return(paste0(median,"% ", "(80% Prediction Interval: ", int_lower,"-",int_upper,"%)"," by the week ending ",fmt_date(reference_date + 21)))
  }
}

# Function to describe the data trend from 1 week prior to 3 weeks ahead

descriptor <- function(loc) {
  
  act_loc <- location_list[[loc]]$actual |> 
    dplyr::filter(target_end_date == (reference_date - 7)) |> 
    mutate(observation = as.numeric(observation))
  
  ens_loc <- location_list[[loc]]$ensemble |>  dplyr::filter(target_end_date == (reference_date + 21))
  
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
  
  actual_observation <- location_list[[loc]]$actual |> dplyr::filter(target_end_date == (reference_date - 7)) |> pull(observation)
  
  if (actual_observation == "Data Not Available") {
    return(TRUE)
  } else {
    return(FALSE)
  }
  
}




