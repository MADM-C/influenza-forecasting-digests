# ==============================
#
#   AUTHENTICATE CREDENTIALS   
#  SALESFORCE MARKETING CLOUD  
#
# ==============================

# This script connects with SalesForce Marketing Cloud (SMC) using the
# REST API, authenticates credentials, and gets updated access token

# ---- Troubleshooting API ----

# if .Renviron edited during active R session reload updated environment

# readRenviron(".Renviron")

# if you're getting an error when you try to use the req_perform() function

# last_resp <- httr2::last_response()
# 
# if (!is.null(last_resp)) {
#   print(resp_status(last_resp))
#   print(resp_body_json(last_resp)) # Prints SMC's specific error message
# }

# ----- Connect to SMC and Authenticate -----

# Fetch credentials from .Renviron
client_id <- Sys.getenv("SMC_CLIENT_ID")
client_secret <- Sys.getenv("SMC_CLIENT_SECRET")
subdomain <- Sys.getenv("SMC_SUBDOMAIN")
account_id <- Sys.getenv("SMC_ACCOUNT_ID")

# Check if required environment variables are set
if (nchar(subdomain) == 0 || nchar(client_id) == 0 || nchar(client_secret) == 0) {
  stop("Missing required SMC credentials in .Renviron file.")
}

# Construct auth endpoint
auth_url <- sprintf("https://%s.auth.marketingcloudapis.com/v2/token", subdomain)

# Build and send token request

auth_resp <- request(auth_url) |> 
  req_body_json(list(
    grant_type = "client_credentials",
    client_id = client_id,
    client_secret = client_secret,
    account_id = account_id
  )) |> 
  req_perform()

# Extract access token
auth_data <- resp_body_json(auth_resp)
access_token <- auth_data$access_token

# Print out scopes available (need to have data_extensions_read & data_extensions_write)
print(auth_data$scope)

# Tokens only valid for 20 minutes
print(paste("Authenticated successfully! Token expires in", auth_data$expires_in, "seconds."))
