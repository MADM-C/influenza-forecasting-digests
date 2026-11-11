# ================================
#   SALESFORCE MARKETING CLOUD   #
#  UPDATE DATA EXTENSION RECORDS #
# ================================

# This script adds subscriber records and preferences from Qualtrics into
# the SFMC data extension. The data is "upserted" so existing subscriber info
# will be updated when new digests are created and new subscribers will be
# added to the data extension

# ----- Pull data extension key and base URL from .Renviron -----

data_ext_key <- Sys.getenv("DATA_EXTENSION_KEY")
rest_base_url <- Sys.getenv("REST_BASE_URL")

# ----- Construct payload with subscriber info from Qualtrics -----
emails <- names(email_list)

payload <- lapply(emails, function(email) {
  
  # pull values for each subscriber
  subscriber_info <- email_list[[email]]
  
  message(paste("Building payload for:", subscriber_info[["email_address"]][1]))
  
  list(
    keys = list(
      email = email
    ),
    values = list(
      firstname = subscriber_info[["first_name"]][1],
      lastname = subscriber_info[["last_name"]][1],
      orgtype = subscriber_info[["organization_type"]][1],
      orgname = subscriber_info[["organization_name"]][1],
      CustomHTML = subscriber_info[["digest_html"]][1]
    )
  )
})

# Strips any residual names from the top-level list so httr2 encodes it as a JSON Array []
payload <- unname(payload)

# ----- Define URL for posting content to data extension -----
post_url <- sprintf("%shub/v1/dataevents/key:%s/rowset", rest_base_url, data_ext_key)

# ----- Execute Request/Post to Data Extension -----
post_resp <- request(post_url) |> 
  req_headers(
    Authorization = paste("Bearer", access_token),
    `Content-Type` = "application/json"
  ) |> 
  req_body_json(payload) |> 
  # convert any http errors to R errors for custom error troubleshooting
  req_error(is_error = \(resp) FALSE) |> 
  req_perform()

# ----- Status Check -----
# Custom error troubleshooting
status_code <- resp_status(post_resp)

if (resp_status(post_resp) == 200) {
  message(sprintf("Successfully upserted %d subscribers to Data Extension.", length(payload)))
} else {
  # Parse error response body if available
  err_body <- tryCatch(resp_body_json(post_resp), error = function(e) "No error payload returned")
  
  # Print the error details to the console for debugging
  print(err_body)
  
  # Stop script execution immediately
  stop(sprintf("SFMC API Request Failed with status code %d. Script execution halted.", status_code), call. = FALSE)
}

