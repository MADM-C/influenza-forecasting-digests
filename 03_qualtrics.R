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

# ----- Pull Survey Data -----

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

# ----- Fix Names for North Carolina, Utah, NYC, Oregon -----
survey_data <- survey_data |> 
  mutate(north_carolina_1 = ifelse(!is.na(north_carolina_1), "nenc", NA),
         north_carolina_2 = ifelse(!is.na(north_carolina_2), "senc", NA),
         north_carolina_3 = ifelse(!is.na(north_carolina_3), "fay area", NA),
         north_carolina_4 = ifelse(!is.na(north_carolina_4), "rtp area", NA),
         north_carolina_6 = ifelse(!is.na(north_carolina_6), "wnc", NA),
         north_carolina_7 = ifelse(!is.na(north_carolina_7), "clt area", NA),
         # fix state name for NY
         state_selection_17 = ifelse(!is.na(state_selection_17), "New York", NA),
         new_york_1 = ifelse(!is.na(new_york_1), "nyc", NA),
         oregon_1 = ifelse(!is.na(oregon_1), "portland or", NA)) |> 
  mutate(across(matches("^utah_(2|6|7|10|11|14|15)$"), \(x) str_remove_all(x, " County"))) |> 
  mutate(utah_15 = str_remove(utah_15, " &"))

# ----- Condense State and Metro Area Columns -----

col_prefixes <- c("state_selection_", "colorado_", "georgia_", "indiana_", "maine_",
              "maryland_", "massachusetts_", "minnesota_", "new_york_", "north_carolina_",
              "oregon_", "south_carolina_","texas_", "utah_", "virginia_")

col_outputs  <- c("my_states","colorado", "georgia", "indiana", "maine",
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
# convert to kebab case
survey_clean[6:20] <- lapply(survey_clean[6:20], clean_kebab)
# unite all metro choices into a single column "my_metros"
survey_clean <- survey_clean |> unite(col = my_metros, c(7:20), sep = ",", remove = TRUE)
# remove New York State from state column
survey_clean$my_states <- survey_clean$my_states |> str_replace_all(",?\\s*new-york\\s*,?", "")
# remove extra punctuation for NA values
survey_clean$my_metros <- survey_clean$my_metros |> str_replace_all(",+", ",") |> str_replace_all("^,|,$", "")

# TEMPORARY REMOVE METRO AREAS -----------------------------------------------
terms <- c("nyc", "new-york", "bear-river", "central", "davis", 
           "salt-lake", "san-juan", "southeast", "southwest", 
           "summit", "tooele", "tri-county", "utah-county", 
           "wasatch", "weber-morgan")

# Combine terms into an OR regex pattern with word boundaries
pattern <- regex(paste0("\\b(", paste(terms, collapse = "|"), ")\\b"), ignore_case = TRUE)

# Clean text vector
survey_clean$my_metros <- survey_clean$my_metros %>%
  str_remove_all(pattern) %>%
  str_replace_all("-+", "-") %>%     # Clean double hyphens (e.g. term--other)
  str_squish() |>
  str_replace_all(",+", ",") |> 
  str_replace_all("^,|,$", "")
