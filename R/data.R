library(zentraR)
library(dplyr)
library(lubridate)
library(jsonlite)
library(tibble)
library(httr)

TZ_DISPLAY <- "Asia/Colombo"

# Ariviyal Nagar Weather Station coordinates (Northern Province, Sri Lanka)
STATION_LAT <- 9.3173
STATION_LON <- 80.3977

SENSOR_COLORS <- c(
  "Air Temperature"         = "#0ea5e9",
  "Relative Humidity"       = "#06b6d4",
  "Water Content"           = "#8b5cf6",
  "Electrical Conductivity" = "#f59e0b",
  "Battery Voltage"         = "#22c55e",
  "Vapor Pressure"          = "#ec4899",
  "Solar Radiation"         = "#eab308"
)

sensor_color <- function(measurement) {
  if (measurement %in% names(SENSOR_COLORS)) SENSOR_COLORS[[measurement]] else "#38bdf8"
}

clean_err <- function(e) {
  gsub("\033\\[[0-9;]*[mK]|\033\\]8;;.*?\033\\\\", "", conditionMessage(e))
}

fetch_readings <- function(device_id, hours = 24, units = "metric") {
  tryCatch({
    zc_get_readings(
      device_id,
      start = now(tzone = "UTC") - lubridate::hours(hours),
      end   = now(tzone = "UTC"),
      units = units,
      progress = FALSE
    )
  }, error = function(e) {
    stop(paste("ZENTRA fetch error:", clean_err(e)))
  })
}

fetch_devices <- function() {
  tryCatch({
    zc_list_devices(expand = c("max_min_timestamp", "settings"))
  }, error = function(e) {
    stop(paste("Device list error:", clean_err(e)))
  })
}

to_colombo <- function(dt) {
  lubridate::with_tz(dt, tzone = TZ_DISPLAY)
}

# ---- Live Weather Radar Frames via RainViewer API (Free, No Key Required) ----
fetch_radar_frames <- function() {
  url <- "https://api.rainviewer.com/public/weather-maps.json"
  tryCatch({
    resp <- httr::GET(url, httr::timeout(6))
    httr::stop_for_status(resp)
    dat  <- jsonlite::fromJSON(httr::content(resp, "text", encoding = "UTF-8"))
    past <- dat$radar$past
    nowc <- dat$radar$nowcast
    frames <- list()
    if (!is.null(past) && nrow(past) > 0) {
      for (i in seq_len(nrow(past))) {
        frames[[length(frames) + 1]] <- list(
          time = past$time[i],
          path = past$path[i],
          type = "Observed"
        )
      }
    }
    if (!is.null(nowc) && nrow(nowc) > 0) {
      for (i in seq_len(nrow(nowc))) {
        frames[[length(frames) + 1]] <- list(
          time = nowc$time[i],
          path = nowc$path[i],
          type = "Forecast"
        )
      }
    }
    if (length(frames) == 0) return(NULL)
    list(host = dat$host, frames = frames)
  }, error = function(e) {
    NULL
  })
}

# ---- Station-Calibrated Forecast Using Open-Meteo NWP + ATMOS 41 Observations ----
fetch_calibrated_forecast <- function(zentra_df = NULL, lat = STATION_LAT, lon = STATION_LON) {
  url <- sprintf(
    paste0(
      "https://api.open-meteo.com/v1/forecast?",
      "latitude=%.4f&longitude=%.4f",
      "&hourly=temperature_2m,relative_humidity_2m,precipitation_probability,weather_code,shortwave_radiation",
      "&daily=weather_code,temperature_2m_max,temperature_2m_min,precipitation_probability_max",
      "&past_days=3&forecast_days=5&timezone=Asia%%2FColombo"
    ),
    lat, lon
  )

  fc <- tryCatch(jsonlite::fromJSON(url), error = function(e) NULL)
  if (is.null(fc) || is.null(fc$hourly)) return(fc)

  fc$is_calibrated      <- FALSE
  fc$calibration_rmse   <- NA_real_
  fc$calibration_bias   <- NA_real_
  fc$calibration_points <- 0L
  fc$hourly$temperature_2m_raw <- fc$hourly$temperature_2m

  if (is.null(zentra_df) || nrow(zentra_df) == 0) return(fc)

  valid_df <- if ("error_code" %in% names(zentra_df)) {
    zentra_df |> filter(error_code == 0)
  } else {
    zentra_df
  }

  obs_temp_df <- valid_df |>
    filter(measurement == "Air Temperature") |>
    mutate(dt_hour = floor_date(to_colombo(datetime), "hour")) |>
    group_by(dt_hour) |>
    summarise(obs_temp = mean(value, na.rm = TRUE), .groups = "drop")

  if (nrow(obs_temp_df) < 4) return(fc)

  om_hourly <- tibble(
    dt_hour = ymd_hm(fc$hourly$time, tz = TZ_DISPLAY),
    hour    = hour(dt_hour),
    om_temp = fc$hourly$temperature_2m
  )

  paired <- inner_join(om_hourly, obs_temp_df, by = "dt_hour") |>
    mutate(bias = obs_temp - om_temp) |>
    filter(!is.na(bias))

  if (nrow(paired) >= 4) {
    hourly_bias <- paired |>
      group_by(hour) |>
      summarise(mean_bias = mean(bias, na.rm = TRUE), .groups = "drop")

    overall_bias <- mean(paired$bias, na.rm = TRUE)
    latest_resid <- last(paired$bias)
    now_col      <- now(tzone = TZ_DISPLAY)

    calibrated <- om_hourly |>
      left_join(hourly_bias, by = "hour") |>
      mutate(
        mean_bias = coalesce(mean_bias, overall_bias),
        lead_hrs  = pmax(0, as.numeric(difftime(dt_hour, now_col, units = "hours"))),
        # Exponentially decaying persistence blend for hours t+1..t+6 + diurnal NWP bias correction
        persist   = latest_resid * exp(-lead_hrs / 3),
        cal_temp  = round(om_temp + 0.70 * mean_bias + 0.30 * persist, 1)
      )

    fc$hourly$temperature_2m <- calibrated$cal_temp
    fc$is_calibrated         <- TRUE
    fc$calibration_rmse      <- round(sqrt(mean(paired$bias^2, na.rm = TRUE)), 2)
    fc$calibration_bias      <- round(overall_bias, 2)
    fc$calibration_points    <- nrow(paired)

    # Also apply mean diurnal offset to 5-day daily min/max if daily block is present
    if (!is.null(fc$daily)) {
      fc$daily$temperature_2m_max <- round(fc$daily$temperature_2m_max + 0.70 * overall_bias, 1)
      fc$daily$temperature_2m_min <- round(fc$daily$temperature_2m_min + 0.70 * overall_bias, 1)
    }
  }

  fc
}

wmo_info <- function(code) {
  c_num <- suppressWarnings(as.integer(code))
  if (is.na(c_num)) c_num <- 0L
  if (c_num == 0L)                  list(label = "Clear Sky",     icon = "fa-sun",                color = "#f59e0b")
  else if (c_num %in% c(1L, 2L))    list(label = "Partly Cloudy", icon = "fa-cloud-sun",          color = "#38bdf8")
  else if (c_num == 3L)             list(label = "Overcast",      icon = "fa-cloud",              color = "#94a3b8")
  else if (c_num %in% c(45L, 48L))  list(label = "Misty",         icon = "fa-smog",               color = "#94a3b8")
  else if (c_num %in% 51L:67L)      list(label = "Rain",          icon = "fa-cloud-rain",         color = "#0ea5e9")
  else if (c_num %in% 80L:82L)      list(label = "Rain Showers",  icon = "fa-cloud-showers-heavy", color = "#0284c7")
  else if (c_num %in% 95L:99L)      list(label = "Thunderstorm",  icon = "fa-bolt",               color = "#eab308")
  else                              list(label = "Fair",          icon = "fa-cloud-sun",          color = "#38bdf8")
}

calc_feels_like <- function(temp_c, rh) {
  if (is.na(temp_c) || is.na(rh) || temp_c < 26) return(temp_c)
  hi <- -8.78469475556 + 1.61139411 * temp_c + 2.33854883889 * rh -
        0.14611605 * temp_c * rh - 0.012308094 * temp_c^2 -
        0.0164248277778 * rh^2 + 0.002211732 * temp_c^2 * rh +
        0.00072546 * temp_c * rh^2 - 0.000003582 * temp_c^2 * rh^2
  round(hi, 1)
}
