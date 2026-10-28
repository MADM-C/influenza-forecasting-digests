# ==========================
# ------ Qualtrics ------- #
# ==========================

# This script pulls survey data from Qualtrics using the qualtRics package and
# the API credentials saved in the .Renviron file.

# For new user: to save credentials in your .Renviron file for future sessions
# use the below code from the qualtrics package or add to file manually

# qualtrics_api_credentials(
#   api_key = "YOUR_API_TOKEN_HERE",
#   base_url = "yourdatacenterid.qualtrics.com",
#   install = TRUE
# )

# The script then cleans the data so that it can be used to build the personalized reports

# ----- Pull Qualtrics Survey Information -----

surveys <- qualtRics::all_surveys()

# ----- Save Full MetroCast Survey ID -----

survey_id <- surveys$id[surveys$name == "Flu MetroCast Forecasting Digests"]

# ----- Pull Response Data -----

survey_data_raw <- fetch_survey(
  surveyID = survey_id,
  verbose = TRUE,
  convert = TRUE
) |> 
  clean_names()

# ----- Clean Respondent Contact Info & Remove Metadata -----

survey_data <- survey_data_raw |> 
  select(-c(1:19)) |>
  rename(
    email_address = q1_4,
    first_name = q1_5,
    last_name = q1_6,
    organization = q1_7,
    forecast_level = q5)

# ----- Condense State and Metro Area Columns -----

col_prefixes <- c("state_selection_", "colorado_", "georgia_", "indiana_", "maine_",
              "maryland_", "massachusetts_", "minnesota_", "new_york_", "north_carolina_",
              "oregon_", "south_carolina_","texas_", "utah_", "virginia_")

col_outputs  <- c("state","colorado", "georgia", "indiana", "maine",
                  "maryland", "massachusetts", "minnesota", "new_york", "north_carolina",
                  "oregon", "south_carolina","texas", "utah", "virginia")

survey_clean <- survey_data

for (i in seq_along(col_prefixes)) {
  survey_clean <- clean_survey_cols(
    survey_clean, 
    prefix = col_prefixes[i], 
    output_col = col_outputs[i]
  )
}

# ----- Clean metro area names -----
survey_clean[7:20] <- lapply(survey_clean[7:20], clean_kebab)
survey_clean <- survey_clean |> unite(col = my_metros, c(7:20), sep = ",", remove = TRUE)
survey_clean$my_metros <- survey_clean$my_metros |> str_replace_all(",+", ",") |> str_replace_all("^,|,$", "")

  

  