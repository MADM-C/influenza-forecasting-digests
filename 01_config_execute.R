# ==========================
#
#     CONFIGURE INPUTS
#     EXECUTE PIPELINE
#
# ==========================

# Run this script to update the metrocast digests with current data based on subscriber preferences.

# Overview of Steps: 
#   - Set the start and end date for the current flu season
#   - Pull subscriber preferences from qualtrics survey
#   - Pull ensemble forecast and latest data from Flu MetroCast Hub
#   - Create plots and text interpretations for all locations
#   - Render a custom HTML digest for each subscriber
#   - Clean up the HTML content for pushing to Salesforce Marketing Cloud
#   - Authorize API for Salesforce Marketing Cloud
#   - Upset the test digest to the test data extension in Salesforce Marketing Cloud
#   - Upset all digest content to the data extension in Salesforce Marketing Cloud

# ----- Source Functions and Packages Script -----

source("02_functions_packages.R")

# ----- Set Season/Date Information -----

# Update Date for File Pulls
current_date <- Sys.Date() # or specify date
reference_date <- get_reference_date(current_date)
current_mmwr <- MMWRweek(reference_date)$MMWRweek

# Set start and end dates based on Flu MetroCast Hub specified season
season_start <- as.Date("2026/10/01")
season_end   <- as.Date("2027/06/30")

# ----- Create and Switch to New GitHub Branch -----

git_branch_create(paste0("digest-",reference_date), checkout = TRUE)

git_push(remote = "origin", set_upstream = TRUE)

# ----- Qualtrics -----
source("03_qualtrics.R")

# select only the most recent qualtrics entry for each email
email_df <- survey_clean |> 
  group_by(email_address) |> 
  slice_tail(n = 1) |> 
  # add empty item in list to insert the HTML for the digest 
  mutate(digest_html = NA,
         reference_date = fmt_date(reference_date)) 
  
# convert data frame into a list with email as the sub-list name
email_list <- split(email_df, email_df$email_address)

# ----- MetroCast Data -----
source("04_metrocast_data.R")

source("06_digest_content.R")

# ----- CHECK!! did you merge updated digest content? -----

proceed <- readline(prompt = "Did you merge the updated digest content to the GitHub? (y/n): ")

if (tolower(proceed) != "y") {
  stop("GitHub has not been updated with new content.")
}

print("Running the rest of the code...")

# ----- Create a custom report for each respondent -----

# cycle through email list to pull selected location inputs and render reports

for (email_key in names(email_list)) {
  
  # extract single row tibble for each email and save as temporary sub_df
  sub_df <- email_list[[email_key]]
  
  my_email <- sub_df[["email_address"]][1]
  message(paste("Processing index", i, ":", my_email))
  
  # Extract states
  raw_states <- sub_df[["my_states"]][1]
  my_states  <- if (!is.na(raw_states) && nchar(raw_states) > 0) {
    trimws(unlist(strsplit(raw_states, split = ",")))
  } else {
    character(0)
  }
  print(my_states)
  
  # Extract metros
  raw_metros <- sub_df[["my_metros"]][1]
  my_metros  <- if (!is.na(raw_metros) && nchar(raw_metros) > 0) {
    trimws(unlist(strsplit(raw_metros, split = ",")))
  } else {
    character(0)
  }
  print(my_metros)
  
  rmarkdown::render(
    input = "weekly_digest_template.Rmd",
    output_format = rmarkdown::html_fragment(self_contained = FALSE),
    output_file = paste0(my_email,".html"),
    output_dir = "digests/",
    params = list(my_states = my_states,
                  my_metros = my_metros,
                  current_date = current_date,
                  season_start = season_start,
                  season_end = season_end),
    quiet = TRUE
  )
  
  # path to rendered html
  html_file <- file.path("digests", paste0(my_email, ".html"))
  
  # parse html as single character string
  html_content <- paste(readLines(html_file, warn = FALSE, encoding = "UTF-8"), collapse = " ")
  
  # Remove HTML comments
  html_content <- gsub("<!--.*?-->", "", html_content)
  
  # Collapse whitespace ONLY adjacent to block-level tags (preserves spaces around <a>, <strong>, etc.)
  block_tags <- "html|head|body|div|p|h[1-6]|ul|ol|li|table|thead|tbody|tr|th|td|blockquote|pre|hr|br|section|header|footer"
  html_content <- gsub(paste0("\\s+(</?(?:", block_tags, ")\\b[^>]*>)"), "\\1", html_content, perl = TRUE)
  html_content <- gsub(paste0("(</?(?:", block_tags, ")\\b[^>]*>)\\s+"), "\\1", html_content, perl = TRUE)
  
  # Collapse multiple internal spaces into one
  html_content <- gsub("\\s{2,}", " ", html_content)
  
  # Strip unused Pandoc IDs and classes
  html_content <- gsub('\\s+(id|data-[a-z0-9-]+)="[^"]*"', "", html_content)
  html_content <- gsub('\\s+class="section[^"]*"', "", html_content)
  
  # Unwrap empty <span> tags
  html_content <- gsub("<span>|</span>", "", html_content)
  
  # Add warning about byte size for html content
  byte_size <- nchar(html_content, type = "bytes")
  message("Payload size: ", round(byte_size / 1024, 2), " KB")
  
  if (byte_size > 85000) {
    warning("Approaching Gmail's 102 KB clipping threshold after SFMC tracking overhead.")
  }
  
  # mutate temporary dataframe
  sub_df$digest_html <- html_content
  
  # assign updated data frame back to the list position
  email_list[[email_key]] <- sub_df
  
}

# ----- Trigger SMC Authorization -----

source("07_salesforce_auth.R")

# ----- Test Data Extension Upsert & SMC Workflow -----

test_mode <- TRUE
emails <- c("madmc@umn.edu","wiita036@umn.edu")

source("08_salesforce_update_records.R")
source("09_salesforce_trigger_email.R")


# ----- CHECK! Were test emails formatted properly? ------

proceed <- readline(prompt = "Were the test emails formatted properly?(y/n): ")

if (tolower(proceed) != "y") {
  stop("Emails were not formatted properly. Make fixes as needed.")
}

print("Running the rest of the code...")

# ----- Full Data Extension Upsert & Execute SMC Workflow -----

test_mode <- FALSE
emails <- names(email_list)

source("08_salesforce_update_records.R")
source("09_salesforce_trigger_email.R")

