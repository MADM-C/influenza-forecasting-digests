# ==================================
#
#   SALESFORCE MARKETING CLOUD     
#    SEND TEST EMAIL TO MADMC  
#
# ==================================

# pull definition key
def_key <- Sys.getenv("TEST_DEFINITION_KEY")

# create unique message key for test email (needs to be unique for each email send)
message_key <- paste0("msg_", format(Sys.time(), "%Y%m%d%H%M%S"),"_", sample(10000:99999, 1))

# construct endpoint
endpoint <- paste0(rest_base_url, "/messaging/v1/email/messages/", message_key)

# pull test subscriber info
test_info <- email_list[[emails]]

# construct payload
payload <- list(
  definitionKey = def_key,
  recipient = list(
    contactKey = emails,
    to = test_info[["email_address"]][1],
    attributes = list(
      CustomHTML = test_info[["digest_html"]][1],
      referencedate = test_info[["reference_date"]][1]
    )
  )
)

# make API request
response <- request(endpoint) |>
  req_auth_bearer_token(access_token) |>
  req_body_json(payload) |>
  req_error(is_error = \(resp) FALSE) |>
  req_perform()

# print out and parse the error message
if (resp_status(response) >= 400) {
  print(resp_body_json(response))
}

