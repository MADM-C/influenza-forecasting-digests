# ==========================
# --- Configure Inputs --- #
# ==========================

# Tell R to make custom reports for each respondent in email list

# ----- Source Functions and Packages Script -----

source("02_functions_packages.R")
source("03_qualtrics.R")

# ----- Set Season/Date Information -----

# Update Date for File Pulls
current_date <- as.Date("2026/10/30")#Sys.Date()

# Set flu season start and end dates
# Note: no forecasts exist before 2025-11-22 — hub season had not started.
season_start <- as.Date("2026/10/01")
season_end   <- as.Date("2027/06/30")

# ----- Create a custom report for each respondent -----

# select only the most recent qualtrics entry for each email
email_df <- survey_clean |> 
  group_by(email_address) |> 
  slice_tail(n = 1) |> 
  # add empty item in list to insert the HTML for the digest 
  mutate(digest_html = NA)
  
# convert data frame into a list with email as the sub-list name
email_list <- setNames(split(email_df, seq(nrow(email_df))), email_df$email_address)

# cycle through email list to pull selected location inputs and render reports

for (i in 1:length(email_list)) {
  
  my_email <- email_list[[i]][1,"email_address"]
  print(my_email)
  
  my_states <- email_list[[i]][1,"my_states"] |> pull() 
  my_states <- unlist(strsplit(my_states, split = ","))
  print(my_states)
  
  my_metros <- email_list[[i]][1, "my_metros"] |> pull()
  my_metros <- unlist(strsplit(my_metros, split = ","))
  print(my_metros)

  rmarkdown::render(
    input = "weekly_digest_template.Rmd",
    output_file = paste0(my_email,".md"),
    output_dir = "output/",
    params = list(my_states = my_states,
                  my_metros = my_metros,
                  current_date = current_date,
                  season_start = season_start,
                  season_end = season_end)
  )
  
  # path to rendered html
  html_file <- str_c("output/",my_email,".html")
  
  # parse html as single character string
  html_content <- readChar(html_file, file.info(html_file)$size)
  
  # add in the html content to the email_list list
  email_list[[i]][1,"digest_html"] <- html_content
  
}

