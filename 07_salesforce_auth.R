# ============================
#  AUTHENTICATE CREDENTIALS  #
#       SALESFORCE MC        #
# ============================

# This script connects with SalesForce Marketing Cloud (SFMC) using the
# REST API, authenticates credentials, and gets updated access token

# ----- Connect to SFMC and Authenticate -----

# if .Renviron edited during active R session reload updated environment
# readRenviron(".Renviron")

# Fetch credentials from .Renviron
client_id <- Sys.getenv("SFMC_CLIENT_ID")
client_secret <- Sys.getenv("SFMC_CLIENT_SECRET")
subdomain <- Sys.getenv("SFMC_SUBDOMAIN")

# Check if required environment variables are set
if (nchar(subdomain) == 0 || nchar(client_id) == 0 || nchar(client_secret) == 0) {
  stop("Missing required SFMC credentials in .Renviron file.")
}

# Construct auth endpoint
auth_url <- sprintf("https://%s.auth.marketingcloudapis.com/v2/token", subdomain)

# Build and send token request

auth_resp <- request(auth_url) |> 
  req_body_json(list(
    grant_type = "client_credentials",
    client_id = client_id,
    client_secret = client_secret
  )) |> 
  req_perform()

# Extract access token
auth_data <- resp_body_json(auth_resp)
access_token <- auth_data$access_token

print(paste("Authenticated successfully! Token expires in", auth_data$expires_in, "seconds."))
