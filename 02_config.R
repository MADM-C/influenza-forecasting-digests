# ==========================
# --- Configure Inputs --- #
# ==========================

# This script is where the email list is read in and user-selected locations
# are loaded.

# ===== Email List =====

# ----- Create token for Google Sheets -----
# NOTE - this isn't working right now, need to figure out how to do it

# only needs to be run once, has been commented out because it already ran
# store tokens in local folder .secrets
# options(gargle_oauth_cache = ".secrets")

# authenticate manually via browser
# gs4_auth(email = "wiita036@umn.edu")

# verify token file was created inside the folder
# list.files(".secrets/")

# authenticate automatically using the cached token
# gs4_deauth()
# gs4_auth(cache = ".secrets", email = wiita036@umn.edu)

email_list <- readxl::read_xlsx("/Users/Sophie/Downloads/Forecasting Digest Email List Sign Up (Responses).xlsx") |> 
  #read_sheet("https://docs.google.com/spreadsheets/d/1Tr8E4VrRqwvsFJvo_FG2lrFM6iI3t0K2NBnYcPFecqQ/edit?gid=1750958762#gid=1750958762") |> 
  clean_names()|> 
  mutate(metro_yn = ifelse(would_you_like_to_receive_metro_area_forecasts_in_addition_to_state_level_forecasts == "Yes, I would like to receive metro area forecasts as well", "yes_metro","no_metro"),
         my_state = ifelse(metro_yn == "yes_metro", paste0(select_the_state_for_which_youd_like_to_receive_forecasting_digests), paste0(select_the_state_youd_like_to_receive_forecasting_digests_for))) 

my_state <- email_list |> pull(my_state)

num_cols <- email_list |> select(contains(my_state)) |> pull() |> str_count(",") + 1

my_metros <- email_list |> select(contains(my_state)) |> str_split_fixed(",",num_cols) |> str_trim() |> str_to_kebab()


# ===== Modify Inputs ===== 

# State Selection
#my_state <- "Minnesota"

# Metro Area Selection
# my_metros <- c("st-paul", "duluth", "minneapolis", "st-cloud", "rochester")

# Update Date for File Pulls
current_date <- as.Date("2026/05/21")#Sys.Date()

# Set flu season start and end dates
# Note: no forecasts exist before 2025-11-22 — hub season had not started.
season_start <- as.Date("2025/10/01")
season_end   <- as.Date("2026/06/30")
