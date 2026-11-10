# ==============================
#  SALESFORCE MARKETING CLOUD  #
#  PULL DATA EXTENSION RECORDS #
# ==============================

# ----- Pull Current Subscriber List from SFMC -----

# Fetch data extension key and base URL from .Renviron for MetroCast Digests

data_ext_key <- Sys.getenv("DATA_EXTENSION_KEY")
rest_base_url <- Sys.getenv("REST_BASE_URL")

# Construct target endpoint for data extension

endpoint_url <- sprintf("%sdata/v1/customobjectdata/key/%s/rowset", rest_base_url, data_ext_key)

# Pull data from the SMFC data extension for MetroCast digests

response <- request(endpoint_url) |> 
  req_headers(
    Authorization = paste("Bearer", access_token),
    `Content-Type` = "application/json"
  ) |> 
  req_perform()

# Parse the JSON Response from SFMC to a data frame readable in R

records_data <- resp_body_json(response)
data_extension_df <- as.data.frame(do.call(rbind, records_data$items))

# view the keys and values
# keys = email
# values = firstname, lastname, orgtype, orgname
head(data_extension_df)
