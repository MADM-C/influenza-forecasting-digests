# ==========================
# --- Configure Inputs --- #
# ==========================

# Tell R to make custom reports for each respondent in email list
# Tell R to make a report for each state to save for historical purposes

# ----- Source Functions and Packages Script -----

source("02_functions_packages.R")

# ----- Set Season/Date Information -----

# Update Date for File Pulls
current_date <- as.Date("2026/05/21")#Sys.Date()

# Set flu season start and end dates
# Note: no forecasts exist before 2025-11-22 — hub season had not started.
season_start <- as.Date("2025/10/01")
season_end   <- as.Date("2026/06/30")

# ----- Create a custom report for each respondent -----

# NOTE: need to figure out how to set up google sheets API when running the script non-interactively
# Commented out lines were used to set up the authentication, but it's not running properly right now

# store tokens in local folder .secrets, should only have to be run 1x
# options(gargle_oauth_cache = ".secrets")

# authenticate manually via browser
# gs4_auth(email = "wiita036@umn.edu")

# verify token file was created inside the folder
# list.files(".secrets/")

# authenticate automatically using the cached token
# gs4_deauth()
# gs4_auth(cache = ".secrets", email = wiita036@umn.edu)

# read in responses from google form
email_list <- readxl::read_xlsx("/Users/Sophie/Downloads/Forecasting Digest Email List Sign Up (Responses).xlsx") |> 
  #read_sheet("https://docs.google.com/spreadsheets/d/1Tr8E4VrRqwvsFJvo_FG2lrFM6iI3t0K2NBnYcPFecqQ/edit?gid=1750958762#gid=1750958762") |> 
  clean_names()|> 
  mutate(metro_yn = ifelse(would_you_like_to_receive_metro_area_forecasts_in_addition_to_state_level_forecasts == "Yes, I would like to receive metro area forecasts as well", "yes_metro","no_metro"),
         my_state = ifelse(metro_yn == "yes_metro", paste0(select_the_state_for_which_youd_like_to_receive_forecasting_digests), paste0(select_the_state_youd_like_to_receive_forecasting_digests_for))) |> 
  head(1)

# # for offline work
# 
# my_state <- email_list[["wiita036@umn.edu"]][1,"my_state"] |> pull()
#                                              
# if (email_list[["wiita036@umn.edu"]][1,"metro_yn"] == "no_metro"){
#     my_metros <- NULL
#   } else{
#     my_metros <- email_list[["wiita036@umn.edu"]] |> select(contains(my_state)) |> str_split_fixed(",",num_cols) |> str_trim() |> str_to_kebab()
# }                                             

# convert data frame into a list with email as the sub-list name
email_list <- setNames(split(email_list_df, seq(nrow(email_list_df))), email_list_df$email_address)

# cycle through email list to pull selected location inputs

for (i in 1:length(email_list)) {
  
  my_email <- email_list[[i]][1,"email_address"]
  print(my_email)
  
  my_state <- email_list[[i]][1,"my_state"] |> pull() # there should only be 1 row for each email
  print(my_state)
  
  num_cols <- email_list[[i]] |> select(contains(my_state)) |> pull() |> str_count(",") + 1
  print(num_cols)
  
  if (email_list[[i]][1,"metro_yn"] == "no_metro"){
    my_metros <- NULL
  } else{
    my_metros <- email_list[[i]] |> select(contains(my_state)) |> str_split_fixed(",",num_cols) |> str_trim() |> str_to_kebab()
  }
  
  print(my_metros)

  rmarkdown::render(
    input = "weekly_digest_template.Rmd",
    output_file = paste0(my_email,".md"),
    output_dir = "output/email_reports",
    params = list(my_state = my_state,
                  my_metros = my_metros,
                  current_date = current_date,
                  season_start = season_start,
                  season_end = season_end)
  )

}

