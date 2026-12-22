# ANWS Weather Station — Background Push Alert Checker
# Run this script every 10-15 minutes via cron or GitHub Actions.
# Checks ZENTRA Cloud (z6-22839) against thresholds and sends a push notification via OneSignal.

library(httr)
library(jsonlite)

ZENTRA_KEY       <- Sys.getenv("ZENTRACLOUD_API_KEY")
DEVICE_ID        <- "z6-22839"
ONESIGNAL_APP_ID <- Sys.getenv("ONESIGNAL_APP_ID")
ONESIGNAL_KEY    <- Sys.getenv("ONESIGNAL_REST_API_KEY")

# Alert thresholds
TEMP_HIGH_C   <- 34.0   # Air Temperature (°C)
SOIL_LOW_VWC  <- 0.20   # TEROS 12 Water Content (m3/m3)

send_push <- function(title, message) {
  if (!nzchar(ONESIGNAL_APP_ID) || !nzchar(ONESIGNAL_KEY)) {
    message("[DRY RUN] ", title, ": ", message)
    return(invisible(NULL))
  }
  POST(
    url = "https://onesignal.com/api/v1/notifications",
    add_headers(
      Authorization = paste("Basic", ONESIGNAL_KEY),
      `Content-Type` = "application/json"
    ),
    body = toJSON(list(
      app_id = ONESIGNAL_APP_ID,
      included_segments = list("All"),
      headings = list(en = title),
      contents = list(en = message)
    ), auto_unbox = TRUE),
    encode = "raw"
  )
}

# Example check structure (adapt to your ZENTRA API response format):
# if (!is.na(latest_temp) && latest_temp >= TEMP_HIGH_C) {
#   send_push("ANWS Heat Alert", sprintf("Air Temperature reached %.1f °C", latest_temp))
# }
# if (!is.na(latest_vwc) && latest_vwc <= SOIL_LOW_VWC) {
#   send_push("ANWS Dry Soil Alert", sprintf("Soil moisture dropped to %.3f m³/m³", latest_vwc))
# }
message("weather_alerts_checker.R template loaded. Configure env vars and schedule via cron/GitHub Actions.")
