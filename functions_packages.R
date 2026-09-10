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
library(plotly)

# ----- Date for Current Ensemble Mean -----

# Construct URL to pull latest epiENGAGE ensemble mean

saturday_date <- function(current_date) {
  
  current_week_day <- lubridate::wday(current_date, label = TRUE, abbr = FALSE) 
  
  # Check that current date is a Thursday or Friday
  
  if (current_week_day == "Thursday") {
    saturday <- current_date + days(2)
  } else if (current_week_day == "Friday") {
    saturday <- current_date + days(1)
  } else {
    stop("It's probably too early to pull the updated ensemble mean!")
  }
  return(saturday)
}