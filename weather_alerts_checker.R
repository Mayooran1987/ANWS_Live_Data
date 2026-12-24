# ANWS Weather Station — Background Push Alert Checker
# Run every 10-15 minutes via cron or GitHub Actions.
# To send a test/welcome notification right away:
#   Rscript weather_alerts_checker.R --test

library(httr)
library(jsonlite)

# ── Configuration (read from environment variables — do NOT hardcode keys) ──
#Sys.setenv(ZENTRACLOUD_API_KEY = "622be7e35dcbee982ab54b9dda30d8c1e3c29c02")

ZENTRA_KEY       <- Sys.getenv("ZENTRACLOUD_API_KEY")
DEVICE_ID        <- "z6-22839"
ONESIGNAL_APP_ID <- Sys.getenv("ONESIGNAL_APP_ID")
ONESIGNAL_KEY    <- Sys.getenv("ONESIGNAL_REST_API_KEY")
STATE_FILE       <- "alert_state.json"   # Tracks last-sent times to avoid spam
COOLDOWN_MINUTES <- 180                  # Min gap between identical alerts (3 hrs)

# ── Built-in Alert Thresholds (no user setup needed) ────────────────────────
THRESHOLDS <- list(
  temp_high_c   = 34.0,   # Air Temperature (°C)
  temp_low_c    = 18.0,   # Cool/Cold Temperature (°C)
  soil_low_vwc  = 0.20,   # TEROS 12 Water Content (m3/m3)
  soil_high_vwc = 0.45,   # Saturated Soil (m3/m3)
  rain_mm       = 5.0,    # Precipitation in last interval (mm)
  wind_high_ms  = 10.0,   # Wind Speed (m/s)
  rh_high_pct   = 92.0    # Very High Humidity (%)
)

# ── OneSignal Push Helper ───────────────────────────────────────────────────
# send_push <- function(title, message, url = NULL) {
#   if (!nzchar(ONESIGNAL_APP_ID) || !nzchar(ONESIGNAL_KEY)) {
#     message("[DRY RUN] ", title, " — ", message)
#     return(TRUE)
#   }
  
  send_push <- function(title, message, url = NULL) {
    message("DEBUG -> APP_ID set: ", nzchar(ONESIGNAL_APP_ID), " | KEY set: ", nzchar(ONESIGNAL_KEY))
    if (!nzchar(ONESIGNAL_APP_ID) || !nzchar(ONESIGNAL_KEY)) {
      message("[DRY RUN] ", title, " — ", message)
      return(TRUE)
    }
  
  payload <- list(
    app_id = ONESIGNAL_APP_ID,
    included_segments = list("All"),
    headings = list(en = title),
    contents = list(en = message)
  )
  if (!is.null(url) && nzchar(url)) {
    payload$url <- url
  }
  
  res <- tryCatch(
    POST(
      url = "https://onesignal.com/api/v1/notifications",
      add_headers(
        Authorization = paste("Basic", ONESIGNAL_KEY), # Try "Key" if v2 returns 401/403
        `Content-Type` = "application/json"
      ),
      body = toJSON(payload, auto_unbox = TRUE),
      encode = "raw",
      timeout(15)
    ),
    error = function(e) {
      message("[ERROR] OneSignal request failed: ", e$message)
      return(NULL)
    }
  )
  
  if (is.null(res)) return(FALSE)
  code <- status_code(res)
  body_txt <- content(res, as = "text", encoding = "UTF-8")
  if (code >= 200 && code < 300) {
    message("[SENT] ", title, " (HTTP ", code, ")")
    return(TRUE)
  } else {
    message("[FAILED] HTTP ", code, ": ", body_txt)
    return(FALSE)
  }
}

# ── Cooldown State Helpers ──────────────────────────────────────────────────
load_state <- function() {
  if (file.exists(STATE_FILE)) {
    tryCatch(fromJSON(STATE_FILE), error = function(e) list())
  } else {
    list()
  }
}

save_state <- function(state) {
  tryCatch(
    write_json(state, STATE_FILE, auto_unbox = TRUE, pretty = TRUE),
    error = function(e) message("Could not save state: ", e$message)
  )
}

can_send <- function(state, alert_key) {
  last_ts <- state[[alert_key]]
  if (is.null(last_ts)) return(TRUE)
  parsed_ts <- as.POSIXct(last_ts, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  if (is.na(parsed_ts)) return(TRUE)
  elapsed_min <- as.numeric(difftime(Sys.time(), parsed_ts, units = "mins"))
  is.na(elapsed_min) || elapsed_min >= COOLDOWN_MINUTES
}

# ── Fetch Latest Reading from ZENTRA Cloud ──────────────────────────────────
fetch_zentra_latest <- function() {
  if (!nzchar(ZENTRA_KEY)) {
    stop("ZENTRACLOUD_API_KEY environment variable is not set.")
  }
  
  start_str <- format(Sys.time() - 3600, "%Y-%m-%d %H:%M:%S", tz = "UTC")
  url <- sprintf(
    "https://zentracloud.com/api/v3/get_readings/?device_sn=%s&start_date=%s&output_format=json",
    DEVICE_ID,
    URLencode(start_str, reserved = TRUE)
  )
  
  res <- GET(
    url,
    add_headers(Authorization = paste("Token", ZENTRA_KEY)),
    timeout(20)
  )
  if (status_code(res) != 200) {
    stop(sprintf("ZENTRA API returned HTTP %d: %s",
                 status_code(res), content(res, as = "text", encoding = "UTF-8")))
  }
  
  content(res, as = "parsed", type = "application/json", simplifyVector = FALSE)
}

# Extract the most recent numeric value for a sensor name substring
get_latest_value <- function(raw, pattern) {
  sensors <- raw$data
  if (is.null(sensors)) return(NA_real_)
  for (sensor_name in names(sensors)) {
    if (grepl(pattern, sensor_name, ignore.case = TRUE)) {
      entries <- sensors[[sensor_name]]
      if (is.list(entries) && length(entries) > 0) {
        vals <- unlist(lapply(entries, function(x) {
          r <- x$readings
          if (is.list(r) && length(r) > 0) r[[length(r)]]$value else NA_real_
        }))
        vals <- suppressWarnings(as.numeric(vals))
        vals <- vals[!is.na(vals)]
        if (length(vals) > 0) return(tail(vals, 1))
      }
    }
  }
  NA_real_
}

# ── Main Execution ──────────────────────────────────────────────────────────
args <- commandArgs(trailingOnly = TRUE)

# 1. Welcome / Test mode (for verifying alerts work right away)
if ("--test" %in% args || "--welcome" %in% args) {
  ok <- send_push(
    title = "ANWS Weather Alerts Active",
    message = "Test alert from Ariviyal Nagar Weather Station (z6-22839). Notifications are working!"
  )
  quit(status = if (ok) 0 else 1)
}

# 2. Normal scheduled check
message("Checking ZENTRA Cloud station ", DEVICE_ID, " ...")
raw <- tryCatch(fetch_zentra_latest(), error = function(e) {
  message("[ERROR] ", e$message)
  quit(status = 1)
})

latest <- list(
  temp = get_latest_value(raw, "Air Temperature"),
  vwc  = get_latest_value(raw, "Water Content"),
  rain = get_latest_value(raw, "Precipitation"),
  wind = get_latest_value(raw, "Wind Speed"),
  rh   = get_latest_value(raw, "Relative Humidity")
)

message(sprintf("Latest readings -> Temp: %.1f C | Soil VWC: %.3f | Rain: %.1f mm | Wind: %.1f m/s | RH: %.0f%%",
                latest$temp, latest$vwc, latest$rain, latest$wind, latest$rh))

alerts <- list(
  list(
    key  = "heat_high",
    cond = !is.na(latest$temp) && latest$temp >= THRESHOLDS$temp_high_c,
    title = "ANWS Heat Alert",
    msg  = sprintf("Air temperature reached %.1f °C (threshold: %.1f °C).", latest$temp, THRESHOLDS$temp_high_c)
  ),
  list(
    key  = "temp_low",
    cond = !is.na(latest$temp) && latest$temp <= THRESHOLDS$temp_low_c,
    title = "ANWS Cool Weather Alert",
    msg  = sprintf("Air temperature dropped to %.1f °C.", latest$temp)
  ),
  list(
    key  = "soil_dry",
    cond = !is.na(latest$vwc) && latest$vwc <= THRESHOLDS$soil_low_vwc,
    title = "ANWS Dry Soil Alert",
    msg  = sprintf("Soil moisture (TEROS 12) dropped to %.3f m³/m³. Consider irrigation.", latest$vwc)
  ),
  list(
    key  = "soil_wet",
    cond = !is.na(latest$vwc) && latest$vwc >= THRESHOLDS$soil_high_vwc,
    title = "ANWS Saturated Soil Alert",
    msg  = sprintf("Soil moisture reached %.3f m³/m³ (near saturation).", latest$vwc)
  ),
  list(
    key  = "rain_heavy",
    cond = !is.na(latest$rain) && latest$rain >= THRESHOLDS$rain_mm,
    title = "ANWS Rain Alert",
    msg  = sprintf("Rainfall detected: %.1f mm in the latest interval.", latest$rain)
  ),
  list(
    key  = "wind_high",
    cond = !is.na(latest$wind) && latest$wind >= THRESHOLDS$wind_high_ms,
    title = "ANWS High Wind Alert",
    msg  = sprintf("Wind speed reached %.1f m/s.", latest$wind)
  ),
  list(
    key  = "humidity_high",
    cond = !is.na(latest$rh) && latest$rh >= THRESHOLDS$rh_high_pct,
    title = "ANWS High Humidity Alert",
    msg  = sprintf("Relative humidity is %.0f%%.", latest$rh)
  )
)

state <- load_state()
sent_count <- 0

for (a in alerts) {
  if (isTRUE(a$cond) && can_send(state, a$key)) {
    if (send_push(a$title, a$msg)) {
      state[[a$key]] <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
      sent_count <- sent_count + 1
    }
  }
}

save_state(state)
message(sprintf("Check complete. %d alert(s) sent.", sent_count))