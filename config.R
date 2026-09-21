# ==========================
# --- Configure Inputs --- #
# ==========================

# This script is where users can edit the inputs to pull data for a specific
# location or date.

# ===== Modify Inputs ===== 

# State Selection
my_state <- "Minnesota"

# Metro Area Selection
# my_metros <- c("st-paul", "duluth", "minneapolis", "st-cloud", "rochester")

# Update Date for File Pulls
current_date <- as.Date("2026/05/21")#Sys.Date()

# Set flu season start and end dates
# Note: no forecasts exist before 2025-11-22 — hub season had not started.
season_start <- as.Date("2025/10/01")
season_end   <- as.Date("2026/06/30")
