# ==================================
#
#   SALESFORCE MARKETING CLOUD     
#  UPDATE DATA EXTENSION RECORDS  
#
# ==================================

# This script adds subscriber records and preferences from Qualtrics into
# the SFMC data extension. The data is "upserted" so existing subscriber info
# will be updated when new digests are created and new subscribers will be
# added to the data extension

# ----- Pull data extension key and base URL from .Renviron -----

data_ext_key <- Sys.getenv("DATA_EXTENSION_KEY")
rest_base_url <- Sys.getenv("REST_BASE_URL")

# ----- Construct payload with subscriber info from Qualtrics -----
emails <- names(email_list)[4] # TESTING W/ JUST MY EMAIL

payload <- lapply(emails, function(email) {
  
  # pull values for each subscriber
  subscriber_info <- email_list[[email]]
  
  message(paste("Building payload for:", subscriber_info[["email_address"]][1]))
  
  list(
    keys = list(
      emailaddress = email
    ),
    values = list(
      firstname = subscriber_info[["first_name"]][1],
      lastname = subscriber_info[["last_name"]][1],
      orgtype = subscriber_info[["organization_type"]][1],
      orgname = subscriber_info[["organization_name"]][1],
      CustomHTML = subscriber_info[["digest_html"]][1],
      referencedate = subscriber_info[["reference_date"]][1]
    )
  )
})

# Strips any residual names from the top-level list so httr2 encodes it as a JSON Array []
payload <- unname(payload)

# ----- Define URL for posting content to data extension -----

post_url <- sprintf("%shub/v1/dataevents/key:%s/rowset", rest_base_url, data_ext_key)

# ----- Execute upsert to Data Extension -----

# create batches for upsetting to data extension
# helps to prevent HTTP 413 errors when pushing large HTML strings
# payload max request size is ~5MB so need to keep the requests small
batch_size <- 25
chunks <- split(payload, ceiling(seq_along(payload) / batch_size))

for (b in seq_along(chunks)) {
  
  message(sprintf("Upserting chunk %d of %d (%d records)...", b, length(chunks), length(chunks[[b]])))
  
  post_resp <- request(post_url) |> 
    req_headers(
      Authorization = paste("Bearer", access_token),
      `Content-Type` = "application/json"
    ) |> 
    req_body_json(chunks[[b]]) |> 
    req_error(is_error = \(resp) FALSE) |> # capture error body and convert to R errors
    req_perform()

  # status checks w/custom messaging
  status_code <- resp_status(post_resp)
  
  if (status_code != 200){
    # Parse error response body if available
    err_body <- if (resp_has_body(post_resp)) {
      tryCatch(
        resp_body_json(post_resp), 
        error = function(e) resp_body_string(post_resp)
      )
    } else {
      "No response body returned by SFMC."
    }
    # Print the error details to the console for debugging
    print(err_body)
    # Stop script execution immediately
    stop(sprintf("API error on batch %d with status %d. Aborting remaining batches.", b, status_code), call. = FALSE)
  } else {
    message(sprintf("Chunk %d successfully processed.", b))
  }
}

message("End-to-end digest rendering and SFMC API upsert completed successfully.")

