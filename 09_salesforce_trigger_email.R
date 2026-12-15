# ======================================
#
#     SALESFORCE MARKETING CLOUD     
#  TRIGGER AUTOMATION STUDIO WORKFLOW  
#
# ======================================

# This script triggers the automation studio workflow in SMC that determines
# whether it's a test email or full email and initiates the email sends

# pull automation key from .renviron
automation_id <- Sys.getenv("AUTOMATION_ID")

# If upsert to data extension was successful (resp_status == 200), trigger
# the weekly automation studio workflow

if (status_code == 200) {
  auto_resp <- request(sprintf("https://%s.rest.marketingcloudapis.com/automation/v1/automations/%s/actions/runallonce", subdomain, automation_id)) |>
    req_auth_bearer_token(access_token) |>
    req_body_json(list()) |>  # Sends "{}" with Content-Type: application/json to avoid misrouting
    req_error(is_error = \(resp) FALSE) |>
    req_perform()
  
  if (resp_status(auto_resp) >= 400) {
    print(resp_body_json(auto_resp))
  } else {
    message("Automation triggered successfully!")
  }
}
