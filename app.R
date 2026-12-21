library(shiny)
library(shinydashboard)
library(bslib)
library(zentraR)
library(dplyr)
library(lubridate)
library(plotly)
library(DT)
library(tibble)
library(jsonlite)
library(httr)
library(leaflet)

source("R/data.R")
source("R/theme.R")

zc_set_key("eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.eyJzdWIiOiJhNTJjYWZlMy1jOTk2LTRjZDEtYmNiNi03N2Q0MTRhZjA3NTciLCJqb2luZWRfYXQiOiIxNzkxNzg2Mzc5In0.yd8sWEbqCk1TrcGvarIVTGMbtwpzi9o7sgp2pflHG9A")

# Global cache shared across mobile reconnects to prevent 429 rate limits
.zentra_cache <- new.env(parent = emptyenv())
.zentra_cache$df          <- NULL
.zentra_cache$fetched_at  <- as.POSIXct(0, origin = "1970-01-01")
.zentra_cache$device_id   <- "z6-22839"
.zentra_cache$hours       <- 72
.zentra_cache$forecast    <- NULL
.zentra_cache$forecast_at <- as.POSIXct(0, origin = "1970-01-01")
.zentra_cache$radar       <- NULL
.zentra_cache$radar_at    <- as.POSIXct(0, origin = "1970-01-01")
.zentra_cache$uv          <- NULL
.zentra_cache$uv_at       <- as.POSIXct(0, origin = "1970-01-01")
.zentra_cache$aqi         <- NULL
.zentra_cache$aqi_at      <- as.POSIXct(0, origin = "1970-01-01")

# Northern Province, Sri Lanka Locations (Default: Ariviyal Nagar Station)
NP_LOCATIONS <- list(
  "Ariviyal Nagar (Station)" = list(name = "Ariviyal Nagar", lat = 9.3183, lon = 80.3999, is_station = TRUE),
  "Kilinochchi"              = list(name = "Kilinochchi",    lat = 9.3961, lon = 80.3982, is_station = FALSE),
  "Jaffna"                   = list(name = "Jaffna",         lat = 9.6615, lon = 80.0255, is_station = FALSE),
  "Point Pedro"              = list(name = "Point Pedro",    lat = 9.8167, lon = 80.2333, is_station = FALSE),
  "Chavakachcheri"           = list(name = "Chavakachcheri", lat = 9.6611, lon = 80.1656, is_station = FALSE),
  "Mullaitivu"               = list(name = "Mullaitivu",     lat = 9.2671, lon = 80.8142, is_station = FALSE),
  "Vavuniya"                 = list(name = "Vavuniya",       lat = 8.7514, lon = 80.4971, is_station = FALSE),
  "Mannar"                   = list(name = "Mannar",         lat = 8.9810, lon = 79.9044, is_station = FALSE)
)

# Per-location cache for Open-Meteo (forecast, UV, AQI)
.zentra_cache$loc_forecast <- list()
.zentra_cache$loc_uv       <- list()
.zentra_cache$loc_aqi      <- list()

# Fetch Open-Meteo forecast for any Northern Province location (cached 20 min per location)
fetch_om_location_forecast <- function(lat, lon, loc_key) {
  entry <- .zentra_cache$loc_forecast[[loc_key]]
  if (!is.null(entry) && as.numeric(difftime(Sys.time(), entry$at, units = "secs")) < 1200) {
    return(entry$data)
  }
  tryCatch({
    res <- httr::GET(
      url = "https://api.open-meteo.com/v1/forecast",
      query = list(
        latitude  = lat,
        longitude = lon,
        current   = "temperature_2m,relative_humidity_2m,apparent_temperature,weather_code,wind_speed_10m,precipitation",
        hourly    = "temperature_2m,precipitation_probability,weather_code,relative_humidity_2m,wind_speed_10m",
        daily     = "weather_code,temperature_2m_max,temperature_2m_min,precipitation_probability_max,uv_index_max",
        timezone  = "Asia/Colombo",
        forecast_days = 7
      ),
      httr::timeout(10)
    )
    if (httr::status_code(res) == 200) {
      dat <- jsonlite::fromJSON(httr::content(res, "text", encoding = "UTF-8"))
      dat$is_calibrated <- FALSE
      .zentra_cache$loc_forecast[[loc_key]] <- list(data = dat, at = Sys.time())
      return(dat)
    }
    NULL
  }, error = function(e) NULL)
}

# Fetch UV Index for a specific location (cached 30 min per location)
fetch_uv_index_loc <- function(lat, lon, loc_key) {
  entry <- .zentra_cache$loc_uv[[loc_key]]
  if (!is.null(entry) && as.numeric(difftime(Sys.time(), entry$at, units = "secs")) < 1800) {
    return(entry$data)
  }
  tryCatch({
    res <- httr::GET(
      url = "https://api.open-meteo.com/v1/forecast",
      query = list(
        latitude  = lat,
        longitude = lon,
        current   = "uv_index",
        hourly    = "uv_index",
        daily     = "uv_index_max",
        timezone  = "Asia/Colombo",
        forecast_days = 2
      ),
      httr::timeout(8)
    )
    if (httr::status_code(res) == 200) {
      dat <- jsonlite::fromJSON(httr::content(res, "text", encoding = "UTF-8"))
      .zentra_cache$loc_uv[[loc_key]] <- list(data = dat, at = Sys.time())
      return(dat)
    }
    NULL
  }, error = function(e) NULL)
}

# Fetch Air Quality Index for a specific location (cached 30 min per location)
fetch_air_quality_loc <- function(lat, lon, loc_key) {
  entry <- .zentra_cache$loc_aqi[[loc_key]]
  if (!is.null(entry) && as.numeric(difftime(Sys.time(), entry$at, units = "secs")) < 1800) {
    return(entry$data)
  }
  tryCatch({
    res <- httr::GET(
      url = "https://air-quality-api.open-meteo.com/v1/air-quality",
      query = list(
        latitude  = lat,
        longitude = lon,
        current   = "us_aqi,european_aqi,pm2_5,pm10,carbon_monoxide,nitrogen_dioxide,sulphur_dioxide,ozone",
        timezone  = "Asia/Colombo"
      ),
      httr::timeout(8)
    )
    if (httr::status_code(res) == 200) {
      dat <- jsonlite::fromJSON(httr::content(res, "text", encoding = "UTF-8"))
      .zentra_cache$loc_aqi[[loc_key]] <- list(data = dat, at = Sys.time())
      return(dat)
    }
    NULL
  }, error = function(e) NULL)
}


# UV Index helper (WHO risk bands & colors)
uv_info <- function(uv) {
  if (is.null(uv) || is.na(uv)) {
    return(list(level = "—", color = "#94a3b8", bg = "rgba(148,163,184,0.18)", advice = "Waiting for UV data."))
  }
  if (uv < 3) {
    list(level = "Low", color = "#4ade80", bg = "rgba(34,197,94,0.18)", advice = "Minimal protection needed. Sunglasses on bright days.")
  } else if (uv < 6) {
    list(level = "Moderate", color = "#fbbf24", bg = "rgba(245,158,11,0.18)", advice = "Seek shade near midday. Wear sunglasses & SPF 30+.")
  } else if (uv < 8) {
    list(level = "High", color = "#fb923c", bg = "rgba(249,115,22,0.18)", advice = "Reduce sun exposure 10 AM–4 PM. Hat, sunglasses & SPF 30+.")
  } else if (uv < 11) {
    list(level = "Very High", color = "#f87171", bg = "rgba(239,68,68,0.18)", advice = "Extra protection required. Avoid midday sun; reapply SPF 30+.")
  } else {
    list(level = "Extreme", color = "#c084fc", bg = "rgba(168,85,247,0.20)", advice = "Avoid outdoor sun exposure during midday hours.")
  }
}


# Fetch live + hourly UV Index from Open-Meteo (cached 30 min)
fetch_uv_index <- function(lat = STATION_LAT, lon = STATION_LON) {
  age <- as.numeric(difftime(Sys.time(), .zentra_cache$uv_at, units = "secs"))
  if (!is.null(.zentra_cache$uv) && age < 1800) {
    return(.zentra_cache$uv)
  }
  tryCatch({
    res <- httr::GET(
      url = "https://api.open-meteo.com/v1/forecast",
      query = list(
        latitude  = lat,
        longitude = lon,
        current   = "uv_index",
        hourly    = "uv_index",
        daily     = "uv_index_max",
        timezone  = "Asia/Colombo",
        forecast_days = 2
      ),
      httr::timeout(8)
    )
    if (httr::status_code(res) == 200) {
      dat <- jsonlite::fromJSON(httr::content(res, "text", encoding = "UTF-8"))
      .zentra_cache$uv    <- dat
      .zentra_cache$uv_at <- Sys.time()
      return(dat)
    }
    NULL
  }, error = function(e) NULL)
}


# Air Quality Index helper (US EPA bands & Weather.com-style colors)
aqi_info <- function(aqi) {
  if (is.null(aqi) || is.na(aqi)) {
    return(list(level = "—", color = "#64748b", bg = "rgba(100,116,139,0.14)", advice = "Waiting for Air Quality data."))
  }
  if (aqi <= 50) {
    list(level = "Good", color = "#16a34a", bg = "rgba(22,163,74,0.14)", advice = "Air quality is satisfactory, and air pollution poses little or no risk.")
  } else if (aqi <= 100) {
    list(level = "Moderate", color = "#ca8a04", bg = "rgba(202,138,4,0.14)", advice = "Acceptable air quality; sensitive individuals should consider limiting prolonged outdoor exertion.")
  } else if (aqi <= 150) {
    list(level = "Unhealthy (Sensitive)", color = "#ea580c", bg = "rgba(234,88,12,0.14)", advice = "Members of sensitive groups may experience health effects. General public is less likely to be affected.")
  } else if (aqi <= 200) {
    list(level = "Unhealthy", color = "#dc2626", bg = "rgba(220,38,38,0.14)", advice = "Everyone may begin to experience health effects; reduce prolonged outdoor exertion.")
  } else if (aqi <= 300) {
    list(level = "Very Unhealthy", color = "#9333ea", bg = "rgba(147,51,234,0.14)", advice = "Health alert: everyone may experience more serious health effects.")
  } else {
    list(level = "Hazardous", color = "#7f1d1d", bg = "rgba(127,29,29,0.16)", advice = "Emergency conditions: avoid all outdoor physical activity.")
  }
}

# Fetch live Air Quality Index & pollutants from Open-Meteo Air Quality API (cached 30 min)
fetch_air_quality <- function(lat = STATION_LAT, lon = STATION_LON) {
  age <- as.numeric(difftime(Sys.time(), .zentra_cache$aqi_at, units = "secs"))
  if (!is.null(.zentra_cache$aqi) && age < 1800) {
    return(.zentra_cache$aqi)
  }
  tryCatch({
    res <- httr::GET(
      url = "https://air-quality-api.open-meteo.com/v1/air-quality",
      query = list(
        latitude  = lat,
        longitude = lon,
        current   = "us_aqi,european_aqi,pm2_5,pm10,carbon_monoxide,nitrogen_dioxide,sulphur_dioxide,ozone",
        timezone  = "Asia/Colombo"
      ),
      httr::timeout(8)
    )
    if (httr::status_code(res) == 200) {
      dat <- jsonlite::fromJSON(httr::content(res, "text", encoding = "UTF-8"))
      .zentra_cache$aqi    <- dat
      .zentra_cache$aqi_at <- Sys.time()
      return(dat)
    }
    NULL
  }, error = function(e) NULL)
}

# ---- Multi-Variable Hybrid Station-Calibrated Forecast Engine ----
# Applies diurnal bias (wd = 0.70) + exponentially decaying persistence (wp = 0.30, tau = 3h)
# to variables with a 1-to-1 match between ATMOS 41 Gen 2 and Open-Meteo NWP.
calibrate_variable_hybrid <- function(obs_df, nwp_times, nwp_vals, var_name,
                                      clamp_min = NULL, clamp_max = NULL,
                                      zero_at_night = FALSE,
                                      wd = 0.70, wp = 0.30, tau = 3.0) {
  if (is.null(obs_df) || nrow(obs_df) == 0 || is.null(nwp_vals) || length(nwp_vals) == 0) {
    return(list(cal = nwp_vals, is_calibrated = FALSE, bias = NA_real_, rmse = NA_real_, n_matched = 0L))
  }
  obs_hr <- obs_df |>
    dplyr::filter(measurement == var_name, port_num == 1) |>
    dplyr::mutate(hr = lubridate::floor_date(datetime, unit = "hour")) |>
    dplyr::group_by(hr) |>
    dplyr::summarise(obs = mean(value, na.rm = TRUE), .groups = "drop")

  if (nrow(obs_hr) < 4) {
    return(list(cal = nwp_vals, is_calibrated = FALSE, bias = NA_real_, rmse = NA_real_, n_matched = nrow(obs_hr)))
  }

  nwp_df <- tibble::tibble(hr = lubridate::floor_date(nwp_times, unit = "hour"), raw = as.numeric(nwp_vals))
  matched <- dplyr::inner_join(obs_hr, nwp_df, by = "hr") |>
    dplyr::filter(is.finite(obs), is.finite(raw)) |>
    dplyr::mutate(err = obs - raw, hod = lubridate::hour(hr))

  if (nrow(matched) < 4) {
    return(list(cal = nwp_vals, is_calibrated = FALSE, bias = NA_real_, rmse = NA_real_, n_matched = nrow(matched)))
  }

  overall_bias <- mean(matched$err, na.rm = TRUE)
  rmse_val     <- sqrt(mean(matched$err^2, na.rm = TRUE))
  diurnal_tbl  <- matched |>
    dplyr::group_by(hod) |>
    dplyr::summarise(b_h = mean(err, na.rm = TRUE), .groups = "drop")

  latest_row <- matched |> dplyr::slice_max(hr, n = 1, with_ties = FALSE)
  t0 <- latest_row$hr[1]
  e0 <- latest_row$err[1]

  hod_all <- lubridate::hour(nwp_df$hr)
  b_h_vec <- diurnal_tbl$b_h[match(hod_all, diurnal_tbl$hod)]
  b_h_vec[is.na(b_h_vec)] <- overall_bias

  dt_hr <- pmax(0, as.numeric(difftime(nwp_df$hr, t0, units = "hours")))
  cal_vals <- as.numeric(nwp_vals) + wd * b_h_vec + wp * e0 * exp(-dt_hr / tau)

  if (!is.null(clamp_min)) cal_vals <- pmax(cal_vals, clamp_min)
  if (!is.null(clamp_max)) cal_vals <- pmin(cal_vals, clamp_max)
  if (isTRUE(zero_at_night)) {
    cal_vals[as.numeric(nwp_vals) <= 0] <- 0
  }

  list(
    cal = cal_vals,
    is_calibrated = TRUE,
    bias = overall_bias,
    rmse = rmse_val,
    n_matched = nrow(matched)
  )
}

# ---- UI ----
ui <- dashboardPage(
  title = "ANWS Weather",
  skin = "blue",
  dashboardHeader(
    title = tags$div(tags$i(class = "fa fa-cloud-sun"), tags$span(" ANWS Weather")),
    titleWidth = 240,
    tags$li(
      class = "dropdown",
      style = "padding: 12px 15px; display: flex; align-items: center; gap: 8px;",
      tags$div(
        style = "display:flex; align-items:center; gap:6px; margin-right:4px;",
        tags$i(class = "fa fa-map-marker-alt", style = "color:#38bdf8; font-size:13px;"),
        tags$div(class = "header-loc-select",
                 selectInput("selected_location", label = NULL,
                             choices = names(NP_LOCATIONS),
                             selected = "Ariviyal Nagar (Station)",
                             width = "175px"))
      ),
      tags$button(
        id = "pwa-install-btn",
        onclick = "installPWA()",
        class = "btn btn-info btn-xs",
        style = "display:none; align-items:center; gap:5px; border-radius:999px; padding:4px 10px;",
        tags$i(class = "fa fa-download"),
        "Install"
      ),
      tags$button(
        id = "alert-toggle-btn",
        onclick = "enableWeatherAlerts()",
        class = "btn btn-default btn-xs",
        style = "border-radius:999px; padding:4px 10px; font-weight:600; font-size:11px; border:1px solid rgba(148,163,184,0.35); background:rgba(15,23,42,0.5); color:#f8fafc;",
        tags$i(class = "fa fa-bell"), " Alerts"
      ),
      uiOutput("status_ui")
    )
  ),
  dashboardSidebar(
    width = 240,
    collapsed = TRUE,
    sidebarMenu(id = "tabs",
                menuItem("Today",     tabName = "dash",      icon = icon("home")),
                menuItem("Charts",    tabName = "charts",    icon = icon("chart-line")),
                menuItem("Analytics", tabName = "analytics", icon = icon("chart-area")),
                menuItem("Raw Data",  tabName = "raw",       icon = icon("table")),
                menuItem("Team",      tabName = "team",      icon = icon("users")),
                menuItem("User Manual", tabName = "manual",  icon = icon("book-open")),
                menuItem("Settings",  tabName = "config",    icon = icon("cog"))
    )
  ),
  dashboardBody(
    zentra_head(),
    tags$style(HTML("
      /* Weather.com-style Animated Backgrounds inside Right Now Card */
      .now-card { position: relative; overflow: hidden; z-index: 1; }
      .now-card > *:not(.wx-anim-bg) { position: relative; z-index: 2; }
      .wx-anim-bg { position: absolute; inset: 0; pointer-events: none; z-index: 1; overflow: hidden; border-radius: inherit; }
      .wx-sun-glow {
        position: absolute; top: -45px; right: -35px; width: 190px; height: 190px; border-radius: 50%;
        background: radial-gradient(circle, rgba(254, 240, 138, 0.40) 0%, rgba(250, 204, 21, 0.12) 45%, transparent 72%);
        animation: wxPulse 4.5s ease-in-out infinite;
      }
      @keyframes wxPulse { 0%, 100% { transform: scale(1); opacity: 0.8; } 50% { transform: scale(1.14); opacity: 1; } }
      .wx-cloud { position: absolute; background: rgba(255, 255, 255, 0.14); border-radius: 999px; filter: blur(8px); animation: wxDrift 22s linear infinite; }
      .wx-cloud.c1 { width: 170px; height: 48px; top: 18px; left: -180px; animation-duration: 24s; }
      .wx-cloud.c2 { width: 130px; height: 38px; top: 68px; left: -150px; animation-duration: 30s; animation-delay: -10s; }
      .wx-cloud.c3 { width: 200px; height: 54px; bottom: 16px; left: -210px; animation-duration: 27s; animation-delay: -5s; }
      @keyframes wxDrift { from { transform: translateX(0); } to { transform: translateX(calc(100vw + 260px)); } }
      .wx-rain-layer {
        position: absolute; inset: -40px 0 0 0;
        background-image: repeating-linear-gradient(110deg, rgba(255,255,255,0) 0px, rgba(255,255,255,0) 22px, rgba(255,255,255,0.24) 23px, rgba(255,255,255,0) 24px);
        background-size: 90px 90px; animation: wxRainFall 0.75s linear infinite; opacity: 0.75;
      }
      @keyframes wxRainFall { from { background-position: 0 0; } to { background-position: -32px 90px; } }
      .wx-storm-flash { position: absolute; inset: 0; background: rgba(255,255,255,0.18); opacity: 0; animation: wxLightning 6.5s infinite; }
      @keyframes wxLightning { 0%, 92%, 96%, 100% { opacity: 0; } 93% { opacity: 0.7; } 94% { opacity: 0.1; } 95% { opacity: 0.55; } }
      @media (prefers-reduced-motion: reduce) {
        .wx-sun-glow, .wx-cloud, .wx-rain-layer, .wx-storm-flash { animation: none !important; }
      }


      /* UV Index & Sun Protection Card — Matching AQI Dark Glassmorphism */
      .uv-card {
        background: rgba(15, 23, 42, 0.68);
        color: #f8fafc;
        border: 1px solid rgba(148, 163, 184, 0.22);
        border-radius: 16px;
        padding: 18px 20px;
        backdrop-filter: blur(12px);
        -webkit-backdrop-filter: blur(12px);
        box-shadow: 0 8px 24px rgba(0, 0, 0, 0.25);
        margin-bottom: 14px;
      }
      .uv-bar-track {
        height: 10px;
        border-radius: 999px;
        background: linear-gradient(90deg, #22c55e 0%, #eab308 25%, #f97316 50%, #ef4444 72%, #a855f7 100%);
        position: relative;
        margin: 12px 0 6px;
      }
      .uv-bar-marker {
        position: absolute;
        top: -4px;
        width: 18px;
        height: 18px;
        border-radius: 50%;
        background: #f8fafc;
        border: 3px solid #0f172a;
        transform: translateX(-50%);
        box-shadow: 0 2px 6px rgba(0,0,0,0.45);
      }

      /* Soil Moisture Profile — TEROS 12 Dark Glassmorphism */
      .soil-profile-card {
        background: rgba(15, 23, 42, 0.68);
        color: #f8fafc;
        border: 1px solid rgba(148, 163, 184, 0.20);
        border-radius: 16px;
        padding: 18px 20px;
        backdrop-filter: blur(12px);
        -webkit-backdrop-filter: blur(12px);
        box-shadow: 0 8px 24px rgba(0, 0, 0, 0.24);
        margin-bottom: 16px;
      }
      .soil-layer-row {
        display: grid;
        grid-template-columns: 74px 1fr 118px;
        align-items: center;
        gap: 14px;
        padding: 11px 12px;
        border-radius: 12px;
        background: rgba(30, 41, 59, 0.55);
        border: 1px solid rgba(148, 163, 184, 0.12);
        margin-bottom: 10px;
        transition: border-color 0.18s ease, transform 0.18s ease;
      }
      .soil-layer-row:last-of-type { margin-bottom: 0; }
      .soil-layer-row:hover {
        border-color: rgba(56, 189, 248, 0.35);
        transform: translateX(2px);
      }
      .soil-depth-badge {
        display: inline-flex;
        align-items: center;
        justify-content: center;
        font-size: 12px;
        font-weight: 700;
        color: #e0f2fe;
        background: rgba(14, 165, 233, 0.18);
        border: 1px solid rgba(56, 189, 248, 0.35);
        border-radius: 999px;
        padding: 5px 10px;
        letter-spacing: 0.02em;
      }
      .soil-bar-track {
        height: 12px;
        border-radius: 999px;
        background: rgba(15, 23, 42, 0.85);
        border: 1px solid rgba(148, 163, 184, 0.18);
        overflow: hidden;
        position: relative;
      }
      .soil-bar-fill {
        height: 100%;
        border-radius: 999px;
        transition: width 0.5s ease;
        box-shadow: 0 0 12px rgba(56, 189, 248, 0.25);
      }
      .soil-val-wrap {
        text-align: right;
      }
      .soil-val-label {
        font-size: 13.5px;
        font-weight: 700;
        color: #f8fafc;
        font-variant-numeric: tabular-nums;
      }
      .soil-status-tag {
        display: inline-block;
        font-size: 10px;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 0.05em;
        margin-top: 2px;
      }

      /* Air Quality Index Card — Dark Glassmorphism */
      .aqi-card {
        background: rgba(15, 23, 42, 0.62);
        color: #f8fafc;
        border: 1px solid rgba(148, 163, 184, 0.22);
        border-radius: 16px;
        padding: 18px 20px;
        backdrop-filter: blur(12px);
        -webkit-backdrop-filter: blur(12px);
        box-shadow: 0 8px 24px rgba(0, 0, 0, 0.25);
        margin-bottom: 14px;
      }
      .aqi-bar-track {
        height: 10px;
        border-radius: 999px;
        background: linear-gradient(90deg, #16a34a 0%, #eab308 25%, #f97316 50%, #dc2626 70%, #9333ea 88%, #7f1d1d 100%);
        position: relative;
        margin: 12px 0 6px;
      }
      .aqi-bar-marker {
        position: absolute;
        top: -4px;
        width: 18px;
        height: 18px;
        border-radius: 50%;
        background: #f8fafc;
        border: 3px solid #0f172a;
        transform: translateX(-50%);
        box-shadow: 0 2px 6px rgba(0,0,0,0.45);
      }
      .aqi-pollutants {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(110px, 1fr));
        gap: 8px;
        margin-top: 12px;
      }
      .aqi-pill {
        background: rgba(30, 41, 59, 0.72);
        border: 1px solid rgba(148, 163, 184, 0.2);
        border-radius: 10px;
        padding: 8px 10px;
        text-align: center;
      }
      .aqi-pill-lbl { font-size: 11px; color: #94a3b8; font-weight: 700; }
      .aqi-pill-val { font-size: 14px; color: #f8fafc; font-weight: 700; margin-top: 2px; }

      /* Station Weather Alerts & Advisories — Polished Dark Glassmorphism */
      .alerts-grid {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(260px, 1fr));
        gap: 12px;
        margin-bottom: 16px;
      }
      .alert-card {
        position: relative;
        background: rgba(15, 23, 42, 0.68);
        border: 1px solid rgba(148, 163, 184, 0.18);
        border-radius: 14px;
        padding: 14px 16px 14px 18px;
        backdrop-filter: blur(12px);
        -webkit-backdrop-filter: blur(12px);
        box-shadow: 0 4px 16px rgba(0, 0, 0, 0.22);
        transition: transform 0.18s ease, border-color 0.18s ease;
        overflow: hidden;
      }
      .alert-card::before {
        content: '';
        position: absolute;
        left: 0; top: 0; bottom: 0;
        width: 4px;
        background: #64748b;
        border-radius: 4px 0 0 4px;
      }
      .alert-card:hover {
        transform: translateY(-2px);
        border-color: rgba(148, 163, 184, 0.34);
      }
      .alert-card.lvl-ok::before   { background: #22c55e; }
      .alert-card.lvl-info::before { background: #38bdf8; }
      .alert-card.lvl-warn::before { background: #f59e0b; }
      .alert-card.lvl-high::before { background: #ef4444; }
      .alert-card.lvl-high { border-color: rgba(239, 68, 68, 0.35); background: rgba(30, 15, 22, 0.72); }
      .alert-card.lvl-warn { border-color: rgba(245, 158, 11, 0.30); }
      .alert-head {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 10px;
        margin-bottom: 8px;
      }
      .alert-name {
        display: flex;
        align-items: center;
        gap: 8px;
        font-size: 13px;
        font-weight: 700;
        color: #f8fafc;
        letter-spacing: 0.01em;
      }
      .alert-icon-box {
        width: 28px;
        height: 28px;
        border-radius: 8px;
        display: inline-flex;
        align-items: center;
        justify-content: center;
        font-size: 13px;
        flex-shrink: 0;
      }
      .lvl-ok   .alert-icon-box { background: rgba(34, 197, 94, 0.16);  color: #4ade80; }
      .lvl-info .alert-icon-box { background: rgba(56, 189, 248, 0.16); color: #38bdf8; }
      .lvl-warn .alert-icon-box { background: rgba(245, 158, 11, 0.16); color: #fbbf24; }
      .lvl-high .alert-icon-box { background: rgba(239, 68, 68, 0.18);  color: #f87171; }
      .alert-badge {
        font-size: 10.5px;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 0.05em;
        padding: 3px 9px;
        border-radius: 999px;
        white-space: nowrap;
      }
      .lvl-ok   .alert-badge { background: rgba(34, 197, 94, 0.15);  color: #4ade80; border: 1px solid rgba(34, 197, 94, 0.35); }
      .lvl-info .alert-badge { background: rgba(56, 189, 248, 0.15); color: #38bdf8; border: 1px solid rgba(56, 189, 248, 0.35); }
      .lvl-warn .alert-badge { background: rgba(245, 158, 11, 0.15); color: #fbbf24; border: 1px solid rgba(245, 158, 11, 0.35); }
      .lvl-high .alert-badge { background: rgba(239, 68, 68, 0.18);  color: #f87171; border: 1px solid rgba(239, 68, 68, 0.42); }
      .alert-msg {
        font-size: 12.5px;
        line-height: 1.5;
        color: #cbd5e1;
        margin: 0;
      }


      /* Activity & Field Forecast — Polished Dark Glassmorphism */
      .activity-grid {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(220px, 1fr));
        gap: 12px;
        margin-bottom: 16px;
      }
      .activity-card {
        position: relative;
        background: rgba(15, 23, 42, 0.68);
        border: 1px solid rgba(148, 163, 184, 0.18);
        border-radius: 14px;
        padding: 15px 16px 14px 18px;
        backdrop-filter: blur(12px);
        -webkit-backdrop-filter: blur(12px);
        box-shadow: 0 4px 16px rgba(0, 0, 0, 0.22);
        transition: transform 0.18s ease, border-color 0.18s ease, box-shadow 0.18s ease;
        overflow: hidden;
      }
      .activity-card::before {
        content: '';
        position: absolute;
        left: 0; top: 0; bottom: 0;
        width: 4px;
        background: #38bdf8;
        border-radius: 4px 0 0 4px;
      }
      .activity-card.accent-ideal::before { background: #22c55e; }
      .activity-card.accent-good::before  { background: #38bdf8; }
      .activity-card.accent-mod::before   { background: #f59e0b; }
      .activity-card.accent-poor::before  { background: #ef4444; }
      .activity-card:hover {
        transform: translateY(-2px);
        border-color: rgba(148, 163, 184, 0.36);
        box-shadow: 0 8px 24px rgba(0, 0, 0, 0.32);
      }
      .activity-top {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 10px;
        margin-bottom: 10px;
      }
      .activity-icon-wrap {
        width: 34px;
        height: 34px;
        border-radius: 10px;
        display: inline-flex;
        align-items: center;
        justify-content: center;
        font-size: 15px;
        flex-shrink: 0;
        border: 1px solid rgba(255, 255, 255, 0.08);
      }
      .activity-badge {
        font-size: 10.5px;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 0.05em;
        padding: 3px 9px;
        border-radius: 999px;
        white-space: nowrap;
      }
      .activity-badge.act-ideal { background: rgba(34, 197, 94, 0.16);  color: #4ade80; border: 1px solid rgba(34, 197, 94, 0.35); }
      .activity-badge.act-good  { background: rgba(56, 189, 248, 0.16); color: #38bdf8; border: 1px solid rgba(56, 189, 248, 0.35); }
      .activity-badge.act-mod   { background: rgba(245, 158, 11, 0.16); color: #fbbf24; border: 1px solid rgba(245, 158, 11, 0.35); }
      .activity-badge.act-poor  { background: rgba(239, 68, 68, 0.18);  color: #f87171; border: 1px solid rgba(239, 68, 68, 0.42); }
      .activity-title {
        font-size: 13.5px;
        font-weight: 700;
        color: #f8fafc;
        margin: 0 0 5px;
        letter-spacing: 0.01em;
      }
      .activity-desc {
        font-size: 12.2px;
        line-height: 1.5;
        color: #cbd5e1;
        margin: 0;
      }



      /* Short-Term Return Level & Period — Dark Glassmorphism Grid */
      .return-grid {
        display: grid;
        grid-template-columns: repeat(auto-fit, minmax(185px, 1fr));
        gap: 12px;
        margin-bottom: 10px;
      }
      .return-card {
        position: relative;
        background: rgba(15, 23, 42, 0.68);
        border: 1px solid rgba(148, 163, 184, 0.18);
        border-radius: 14px;
        padding: 15px 16px 14px 18px;
        backdrop-filter: blur(12px);
        -webkit-backdrop-filter: blur(12px);
        box-shadow: 0 4px 16px rgba(0, 0, 0, 0.22);
        overflow: hidden;
        transition: transform 0.18s ease, border-color 0.18s ease;
      }
      .return-card::before {
        content: '';
        position: absolute;
        left: 0; top: 0; bottom: 0;
        width: 4px;
        background: var(--rc-accent, #38bdf8);
      }
      .return-card:hover {
        transform: translateY(-2px);
        border-color: rgba(148, 163, 184, 0.36);
      }
      .return-top {
        display: flex;
        align-items: center;
        justify-content: space-between;
        gap: 8px;
        margin-bottom: 6px;
      }
      .return-lbl {
        font-size: 11px;
        font-weight: 700;
        text-transform: uppercase;
        letter-spacing: 0.05em;
        color: #94a3b8;
      }
      .return-tag {
        font-size: 10px;
        font-weight: 700;
        padding: 2px 8px;
        border-radius: 999px;
        background: rgba(148, 163, 184, 0.14);
        color: #e2e8f0;
        border: 1px solid rgba(148, 163, 184, 0.25);
        white-space: nowrap;
      }
      .return-val {
        font-size: 26px;
        font-weight: 800;
        color: #f8fafc;
        line-height: 1.15;
        font-variant-numeric: tabular-nums;
      }
      .return-unit {
        font-size: 13px;
        font-weight: 600;
        color: #94a3b8;
        margin-left: 3px;
      }
      .return-sub {
        font-size: 11.5px;
        color: #cbd5e1;
        margin-top: 6px;
        line-height: 1.35;
      }
      .return-meta-bar {
        display: flex;
        justify-content: space-between;
        align-items: center;
        flex-wrap: wrap;
        gap: 8px;
        font-size: 11.5px;
        color: #94a3b8;
        margin-top: 2px;
        margin-bottom: 12px;
      }

      /* Compact Location Selector in Top Header Bar */
      .header-loc-select .form-group { margin-bottom: 0 !important; }
      .header-loc-select .selectize-input {
        background: rgba(15, 23, 42, 0.72) !important;
        border: 1px solid rgba(148, 163, 184, 0.32) !important;
        color: #f8fafc !important;
        border-radius: 999px !important;
        padding: 3px 26px 3px 11px !important;
        min-height: 26px !important;
        font-size: 11.5px !important;
        font-weight: 600 !important;
        line-height: 18px !important;
        box-shadow: none !important;
      }
      .header-loc-select .selectize-input > input { color: #f8fafc !important; font-size: 11.5px !important; }
      .header-loc-select .selectize-input::after { right: 10px !important; border-color: #94a3b8 transparent transparent transparent !important; }
      .header-loc-select .selectize-dropdown {
        background: #0f172a !important;
        border: 1px solid rgba(148, 163, 184, 0.28) !important;
        color: #f8fafc !important;
        border-radius: 10px !important;
        font-size: 12px !important;
        z-index: 1050 !important;
      }
      .header-loc-select .selectize-dropdown .option { color: #cbd5e1 !important; padding: 6px 10px !important; }
      .header-loc-select .selectize-dropdown .active { background: rgba(56, 189, 248, 0.22) !important; color: #f8fafc !important; }
      @media (max-width: 767px) {
        .header-loc-select { width: 130px; }
        .header-loc-select .selectize-control { width: 130px !important; }
      }

      /* Location Selector Bar — Dark Glassmorphism */
      .loc-selector-bar {
        display: flex; align-items: center; justify-content: space-between;
        flex-wrap: wrap; gap: 10px;
        background: rgba(15, 23, 42, 0.62);
        border: 1px solid rgba(148, 163, 184, 0.22);
        border-radius: 12px; padding: 10px 16px; margin-bottom: 14px;
        backdrop-filter: blur(12px); -webkit-backdrop-filter: blur(12px);
      }
        ")),

    tags$script(HTML("

      (function() {
        var params = new URLSearchParams(window.location.search);
        if (params.get('mode') === 'widget') {
          document.addEventListener('DOMContentLoaded', function() {
            document.body.classList.add('anws-widget-mode');
          });
        }
      })();

      // PWA Service Worker registration + Update Available banner
      let newWorker = null;
      function showUpdateBanner() {
        var el = document.getElementById('pwa-update-banner');
        if (el) el.style.display = 'flex';
      }
      function applyAppUpdate() {
        if (newWorker) {
          newWorker.postMessage({ type: 'SKIP_WAITING' });
        } else {
          window.location.reload();
        }
      }
      if ('serviceWorker' in navigator) {
        window.addEventListener('load', function() {
          navigator.serviceWorker.register('sw.js', { updateViaCache: 'none' }).then(function(reg) {
            if (reg.waiting) {
              newWorker = reg.waiting;
              showUpdateBanner();
            }
            reg.addEventListener('updatefound', function() {
              newWorker = reg.installing;
              if (newWorker) {
                newWorker.addEventListener('statechange', function() {
                  if (newWorker.state === 'installed' && navigator.serviceWorker.controller) {
                    showUpdateBanner();
                  }
                });
              }
            });
          }).catch(function(err) {
            console.log('SW registration failed:', err);
          });
          var refreshing = false;
          navigator.serviceWorker.addEventListener('controllerchange', function() {
            if (!refreshing) {
              refreshing = true;
              window.location.reload();
            }
          });
        });
      }

      // Browser / PWA Weather Alert Notification permission request
      function enableWeatherAlerts() {
        if (!('Notification' in window)) {
          alert('Push notifications are not supported in this browser.');
          return;
        }
        Notification.requestPermission().then(function(permission) {
          var btn = document.getElementById('alert-toggle-btn');
          if (permission === 'granted') {
            if (btn) {
              btn.innerHTML = '<i class=\"fa fa-bell\"></i> Alerts On';
              btn.classList.remove('btn-default');
              btn.classList.add('btn-success');
            }
            new Notification('ANWS Weather Alerts Enabled', {
              body: 'You will be notified of major weather changes at Ariviyal Nagar Station.',
              icon: 'icon-192.png'
            });
          } else {
            alert('Notification permission was ' + permission + '. Enable it in browser settings.');
          }
        });
      }
    ")),
    tags$div(
      id = "pwa-update-banner",
      style = "display:none; position:fixed; bottom:74px; left:50%; transform:translateX(-50%); z-index:9999; background:#0f172a; color:#f8fafc; border:1px solid #38bdf8; border-radius:999px; padding:8px 14px; align-items:center; gap:10px; box-shadow:0 8px 24px rgba(0,0,0,0.45); font-size:12.5px;",
      tags$span("A new version of ANWS Weather is available."),
      tags$button(
        onclick = "applyAppUpdate()",
        class = "btn btn-info btn-xs",
        style = "border-radius:999px; font-weight:700; padding:3px 10px;",
        "Update Now"
      )
    ),
    tabItems(
      # ---------- TODAY (HOME: HERO + RIGHT NOW + LIVE RADAR + CALIBRATED FORECAST + SENSORS) ----------
      tabItem("dash",
              div(class = "hero-banner",
                  div(class = "hero-overlay",
                      tags$h3("Ariviyal Nagar Weather Station"),
                      tags$p("ATMOS 41 Gen 2 Telemetry & Station-Calibrated Forecast • Northern Province, Sri Lanka")
                  )
              ),
              fluidRow(column(12, uiOutput("error_banner"))),
              

              
              div(style = "display:flex; justify-content:flex-end; margin-bottom:8px;",
                  uiOutput("location_source_badge")),
              div(class = "section-kicker",
                  tags$span("RIGHT NOW • ATMOS 41 GEN 2"),
                  tags$span("Colombo Time (UTC+5:30)")),
              uiOutput("now_card_ui"),
              

              div(class = "section-kicker",
                  tags$span("HOURLY FORECAST • NEXT 24 HOURS"),
                  uiOutput("cal_badge_ui")),
              uiOutput("hourly_forecast_ui"),
              
              div(class = "section-kicker",
                  tags$span("5-DAY OUTLOOK"),
                  tags$span("Calibrated Min / Max °C")),
              uiOutput("daily_forecast_ui"),

              div(class = "section-kicker",
                  tags$span("UV INDEX & SUN PROTECTION"),
                  tags$span("Open-Meteo UV • ATMOS 41 Solar Fallback")),
              uiOutput("uv_index_card_ui"),

              div(class = "section-kicker",
                  tags$span("AIR QUALITY & POLLUTION INDEX"),
                  tags$span("Open-Meteo Air Quality • CAMS Global")),
              uiOutput("aqi_card_ui"),

              div(class = "section-kicker",
                  tags$span("STATION WEATHER ALERTS & ADVISORIES"),
                  tags$span("Heat • Rain • UV • Fog • Wind • Lightning • Soil")),
              uiOutput("station_alerts_ui"),

              div(class = "section-kicker",
                  tags$span("ACTIVITY & FIELD FORECAST"),
                  tags$span("Live Conditions from ATMOS 41 & TEROS 12")),
              uiOutput("activity_forecast_ui"),
              
              div(class = "section-kicker",
                  tags$span("LIVE WEATHER PATTERN & RADAR"),
                  tags$span(sprintf("Station: %.4f°N, %.4f°E", STATION_LAT, STATION_LON))),
              div(
                class = "radar-card",
                div(
                  class = "radar-header",
                  div(
                    tags$span(class = "radar-live-badge",
                              tags$span(class = "radar-live-dot"), "Animated Live Weather Map"),
                    tags$div(style = "font-size:12px; color:#94a3b8; margin-top:2px;",
                             "Ariviyal Nagar Weather Station • Wind, Rain, Clouds & Precipitation Radar")
                  ),
                  div(
                    class = "radar-actions",
                    radioButtons(
                      "map_mode", label = NULL, inline = TRUE,
                      choices = c("Live Pattern (Windy)" = "windy", "Radar Loop (Leaflet)" = "radar"),
                      selected = "windy"
                    )
                  )
                ),
                conditionalPanel(
                  condition = "input.map_mode == 'windy'",
                  div(
                    class = "radar-controls",
                    style = "border-top:none; border-bottom:1px solid var(--border); padding:8px 18px;",
                    tags$span(style = "font-size:12px; font-weight:600; color:#94a3b8;", "Layer:"),
                    selectInput(
                      "windy_overlay", label = NULL,
                      choices = c(
                        "Rain & Thunder" = "rain",
                        "Wind Flow"      = "wind",
                        "Cloud Cover"    = "clouds",
                        "Temperature"    = "temp",
                        "Humidity"       = "rh"
                      ),
                      selected = "temp",
                      width = "165px"
                    )
                  ),
                  uiOutput("home_weather_pattern_ui")
                ),
                conditionalPanel(
                  condition = "input.map_mode == 'radar'",
                  div(
                    class = "radar-controls",
                    style = "border-top:none; border-bottom:1px solid var(--border); justify-content:flex-end;",
                    actionButton("radar_center", "Center Station", icon = icon("crosshairs"),
                                 class = "btn btn-sm btn-default"),
                    actionButton("radar_refresh", "Refresh", icon = icon("sync"),
                                 class = "btn btn-sm btn-info")
                  ),
                  leaflet::leafletOutput("home_radar_map", height = "400px"),
                  div(
                    class = "radar-controls",
                    actionButton("radar_play", label = "Pause", icon = icon("pause"),
                                 class = "btn btn-sm btn-primary", style = "min-width:86px; border-radius:999px;"),
                    tags$div(style = "flex:1; min-width:140px;",
                             uiOutput("radar_slider_ui")),
                    div(class = "radar-timestamp", textOutput("radar_time_label", inline = TRUE))
                  )
                )
              ),

              
              div(class = "section-kicker",
                  tags$span("SOIL MOISTURE PROFILE • TEROS 12"),
                  tags$span("10 cm • 20 cm • 30 cm Depths")),
              uiOutput("soil_profile_ui"),

              div(class = "section-kicker",
                  tags$span("SHORT-TERM RETURN LEVEL & PERIOD • ATMOS 41"),
                  tags$span("Air Temp Gumbel Fit (Hourly Maxima)")),
              uiOutput("home_return_summary_ui"),

              div(class = "section-kicker",
                  tags$span("LIVE FIELD SENSORS"),
                  tags$span("ZENTRA Cloud")),
              uiOutput("all_latest_cards"),
              
              br(),
              div(style = "text-align:center; margin-bottom: 14px;",
                  tags$button(
                    class = "btn btn-primary",
                    onclick = "switchMobileTab('charts')",
                    tags$i(class = "fa fa-chart-line"),
                    " Explore Trend & Forecast Verification Charts"
                  )
              ),
              div(class = "dev-footer",
                  "Developer and Maintainer: Dr T. Mayooran | Email: mayooran@eng.jfn.ac.lk")
      ),
      
      # ---------- CHARTS (ALL FIGURES + STATION-CALIBRATED FORECAST VERIFICATION) ----------
      tabItem("charts",
              fluidRow(
                box(title = "ATMOS 41 Observations vs Station-Calibrated Forecast", width = 12,
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_forecast_verify", height = 340))
              ),
              fluidRow(
                box(title = "Primary Measurement — Colombo Time", width = 12,
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_primary", height = 340))
              ),
              fluidRow(
                box(title = "All Measurements — History Window",
                    width = 12, status = "primary", solidHeader = TRUE,
                    uiOutput("multi_plots"))
              ),
              fluidRow(
                box(title = "Single Sensor Detail", width = 12,
                    status = "primary", solidHeader = TRUE,
                    div(style = "max-width: 320px;", uiOutput("sensor_selector")),
                    plotlyOutput("plot_selected", height = 360))
              )
      ),
      
      # ---------- ANALYTICS ----------
      tabItem("analytics",
              fluidRow(
                box(width = 12, status = "primary", solidHeader = TRUE,
                    title = "Analytics Sensor Focus",
                    fluidRow(
                      column(6, div(style = "max-width: 320px;", uiOutput("analytics_sensor_selector"))),
                      column(6, div(style = "max-width: 320px;", uiOutput("analytics_port_selector")))
                    ))
              ),
              fluidRow(
                box(title = "Diurnal Profile (Hour-of-Day Average)", width = 6,
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_diurnal", height = 300)),
                box(title = "Daily Min / Mean / Max Envelope", width = 6,
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_daily_range", height = 300))
              ),
              fluidRow(
                box(title = "Measurement Heatmap (Day x Hour)", width = 12,
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_heatmap", height = 360))
              ),
              fluidRow(
                box(title = "Value Distribution", width = 6,
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_hist", height = 280)),
                box(title = "Temperature vs Humidity", width = 6,
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_scatter", height = 280))
              ),
              fluidRow(
                box(title = "Short-Term Return Level & Return Period (Extreme Value)", width = 12,
                    status = "primary", solidHeader = TRUE,
                    tags$p(style = "font-size:12px; color:#94a3b8; margin-bottom:10px;",
                           "Empirical Weibull plotting position & Gumbel fit over the selected history window (hourly maxima) for the focused sensor above."),
                    fluidRow(
                      column(8, plotlyOutput("plot_return_level", height = 310)),
                      column(4, uiOutput("return_level_table_ui"))
                    ))
              ),
              fluidRow(
                box(title = "Live Comfort & Status Gauges", width = 12,
                    status = "primary", solidHeader = TRUE,
                    plotlyOutput("plot_gauges", height = 280))
              )
      ),
      
      # ---------- RAW DATA ----------
      tabItem("raw",
              box(title = "Raw Readings — Colombo Time", width = 12, status = "primary",
                  solidHeader = TRUE,
                  downloadButton("download_csv", "Download CSV", class = "btn-success"),
                  br(), br(), DTOutput("raw_table"))
      ),
      
      # ---------- TEAM (5 STATION MEMBERS) ----------
      tabItem("team",
              div(class = "section-kicker",
                  tags$span("STATION TEAM • 5 MEMBERS"),
                  tags$span("Ariviyal Nagar Weather Station")),
              uiOutput("team_cards_ui"),
              br(),
              div(class = "dev-footer",
                  "Replace placeholder photos in www/ (member1.jpg – member5.jpg) and edit names/summaries in app.R")
      ),
      
      # ---------- USER MANUAL ----------
      tabItem("manual",
              div(class = "section-kicker",
                  tags$span("USER MANUAL & DOCUMENTATION"),
                  tags$span("Ariviyal Nagar Weather Station • z6-22839 • v42")),
              fluidRow(
                column(12,
                  div(class = "metric-card", style = "border-left-color:#0ea5e9; margin-bottom:16px;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-compass"), " 1. Welcome & Station Overview"),
                    tags$p(style = "font-size:13.5px; line-height:1.6;",
                      "The Ariviyal Nagar Weather Station (ANWS) dashboard displays live environmental telemetry from ",
                      tags$strong("ZENTRA Cloud (Device z6-22839)"),
                      " in Northern Province, Sri Lanka (9.3183°N, 80.3999°E). All timestamps are shown in ",
                      tags$strong("Colombo Time (Asia/Colombo, UTC+5:30)"),
                      ". The app uses a unified dark glassmorphism design optimized for high contrast and readability across desktop and mobile devices.")
                  )
                )
              ),
              fluidRow(
                column(6,
                  div(class = "metric-card", style = "border-left-color:#22c55e; margin-bottom:16px; height:100%;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-microchip"), " 2. Sensor Port Mapping"),
                    tags$ul(style = "font-size:13px; line-height:1.7; padding-left:18px; margin-bottom:0;",
                      tags$li(tags$strong("Port 1 — ATMOS 41 Gen 2:"), " All-in-one weather station (Air Temp, RH, Solar Radiation, Vapor Pressure, Wind, Rain, Pressure)."),
                      tags$li(tags$strong("Port 2 — TEROS 12 (10 cm):"), " Shallow soil moisture (VWC, m³/m³), soil temperature (°C), and bulk EC."),
                      tags$li(tags$strong("Port 3 — TEROS 12 (20 cm):"), " Mid-depth soil moisture (VWC, m³/m³), soil temperature (°C), and bulk EC."),
                      tags$li(tags$strong("Port 4 — TEROS 12 (30 cm):"), " Deep soil moisture (VWC, m³/m³), soil temperature (°C), and bulk EC.")
                    )
                  )
                ),
                column(6,
                  div(class = "metric-card", style = "border-left-color:#8b5cf6; margin-bottom:16px; height:100%;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-layer-group"), " 3. Dashboard Tabs Guide"),
                    tags$ul(style = "font-size:13px; line-height:1.7; padding-left:18px; margin-bottom:0;",
                      tags$li(tags$strong("Today:"), " Live Right Now card, Windy/Leaflet radar map, 24-hour forecast, 5-day outlook, UV Index (dark glassmorphism card with gradient bar and current-value marker), Air Quality Index (AQI), Station Alerts, Activity & Field Forecast, color-coded TEROS 12 soil moisture profile (Dry / Moderate / Optimal / Wet in 3-decimal m³/m³), Short-Term Return Level summary cards, and latest sensor cards. Switch towns anytime using the ", tags$strong("Location selector in the top-right corner"), " of the header bar."),
                      tags$li(tags$strong("Charts:"), " Forecast verification (ATMOS 41 vs Open-Meteo), primary temperature trend, multi-sensor history, and single-sensor depth selector."),
                      tags$li(tags$strong("Analytics:"), " Diurnal hour-of-day profile, daily min/mean/max envelope, day×hour heatmap, distribution histogram, Temp vs Humidity scatter, Short-Term Return Level & Return Period (Gumbel curve + table), and crisp Live Comfort & Status Gauges."),
                      tags$li(tags$strong("Raw Data:"), " Searchable table of all readings with one-click ", tags$strong("Download CSV"), " export."),
                      tags$li(tags$strong("Team, User Manual & Settings:"), " Station team profiles, full documentation, API key configuration, history window (12–720 h), and auto-refresh interval.")
                    )
                  )
                )
              ),
              fluidRow(
                column(6,
                  div(class = "metric-card", style = "border-left-color:#10b981; margin-bottom:16px; height:100%;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-running"), " 4. Activity & Field Forecast"),
                    tags$p(style = "font-size:12.5px; line-height:1.5; margin-bottom:8px;",
                      "Displayed on the ", tags$strong("Today"), " tab, these 5 live recommendation cards combine ATMOS 41 weather, TEROS 12 (10 cm) soil moisture, and 3-hour rain probability:"),
                    tags$ul(style = "font-size:12.5px; line-height:1.65; padding-left:18px; margin-bottom:0;",
                      tags$li(tags$strong("Running & Walking:"), " Rates comfort from Air Temp, Humidity, and rain risk (Ideal / Good / Caution / Poor)."),
                      tags$li(tags$strong("Field Irrigation:"), " Recommends watering when 10 cm VWC is low (< 0.22 m³/m³) or advises holding off if rain is likely (≥ 55%)."),
                      tags$li(tags$strong("Laundry & Drying:"), " Uses Solar Radiation (W/m²), Humidity, and rain chance to gauge drying speed."),
                      tags$li(tags$strong("Commuting & Sky/Photography:"), " Flags wet-road risks and clear-sky visibility windows.")
                    )
                  )
                ),
                column(6,
                  div(class = "metric-card", style = "border-left-color:#f43f5e; margin-bottom:16px; height:100%;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-chart-area"), " 5. Short-Term Return Level & Period"),
                    tags$p(style = "font-size:12.5px; line-height:1.5; margin-bottom:8px;",
                      "Estimates short-term extreme values using hourly block maxima over your selected history window (requires at least 6 hours of data):"),
                    tags$ul(style = "font-size:12.5px; line-height:1.65; padding-left:18px; margin-bottom:0;",
                      tags$li(tags$strong("Front Page Summary (Today Tab):"), " Shows 12 h, 24 h (1d), 72 h (3d) return levels and Observed Max for ATMOS 41 Air Temperature, with a quick link to the full curve."),
                      tags$li(tags$strong("Full Analysis (Analytics Tab):"), " Plots empirical Weibull plotting positions alongside a method-of-moments ", tags$strong("Gumbel fit curve"), " (μ, β) on a log-scale return period axis."),
                      tags$li(tags$strong("Estimated Table:"), " Lists return levels for 2 h, 6 h, 12 h, 24 h (1d), 48 h (2d), 72 h (3d), and 168 h (7d) for whichever sensor and port/depth is selected.")
                    )
                  )
                )
              ),
              fluidRow(
                column(6,
                  div(class = "metric-card", style = "border-left-color:#f97316; margin-bottom:16px; height:100%;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-cloud-sun-rain"), " 6. Live Weather Maps & Radar"),
                    tags$ul(style = "font-size:13px; line-height:1.7; padding-left:18px; margin-bottom:0;",
                      tags$li(tags$strong("Live Pattern (Windy):"), " Switch layers between Rain & Thunder, Wind Flow, Cloud Cover, Temperature, and Humidity."),
                      tags$li(tags$strong("Radar Loop (Leaflet):"), " View animated RainViewer precipitation tiles over OpenStreetMap or Esri Satellite. Use ", tags$strong("Play/Pause"), ", the timeline slider, ", tags$strong("Center Station"), ", and ", tags$strong("Refresh"), ".")
                    )
                  )
                ),
                column(6,
                  div(class = "metric-card", style = "border-left-color:#06b6d4; margin-bottom:16px; height:100%;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-bell"), " 7. Weather Alerts & Push Updates"),
                    tags$ul(style = "font-size:13px; line-height:1.7; padding-left:18px; margin-bottom:0;",
                      tags$li(tags$strong("Browser / PWA Alerts:"), " Click the ", tags$strong("Alerts"), " button in the top-right header to grant notification permission for local weather alerts."),
                      tags$li(tags$strong("Background Push (Optional):"), " Includes a ", tags$code("weather_alerts_checker.R"), " template for scheduling threshold checks (e.g., high temperature or dry soil) via cron or GitHub Actions with OneSignal."),
                      tags$li(tags$strong("Update Now Banner:"), " When a new app version is deployed, previously installed PWA users automatically receive an in-app ", tags$strong("Update Now"), " prompt at the bottom of the screen.")
                    )
                  )
                )
              ),
              fluidRow(
                column(6,
                  div(class = "metric-card", style = "border-left-color:#38bdf8; margin-bottom:16px; height:100%;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-mobile-alt"), " 8. Installing the App & Mini Widget"),
                    tags$ul(style = "font-size:13px; line-height:1.7; padding-left:18px; margin-bottom:0;",
                      tags$li(tags$strong("Android (Chrome):"), " Tap the ", tags$strong("Install"), " button in the top bar (or ", tags$strong("⋮ → Install app / Add to Home screen"), ")."),
                      tags$li(tags$strong("Desktop (Chrome/Edge):"), " Click the install icon in the address bar. Right-click the installed icon for quick-launch shortcuts (Today, Charts, Analytics, Raw Data)."),
                      tags$li(tags$strong("iPhone / iPad (Safari):"), " Tap ", tags$strong("Share → Add to Home Screen"), "."),
                      tags$li(tags$strong("Mini Widget View:"), " Open ", tags$code("?mode=widget"), " in your browser for a compact live station view (hides header, sidebar, and maps).")
                    )
                  )
                ),
                column(6,
                  div(class = "metric-card", style = "border-left-color:#eab308; margin-bottom:16px; height:100%;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-tools"), " 9. Rate Limits, Calibration & Support"),
                    tags$ul(style = "font-size:13px; line-height:1.7; padding-left:18px; margin-bottom:0;",
                      tags$li(tags$strong("ZENTRA Rate Limit (429):"), " ZENTRA Cloud allows roughly 1 request per minute. The app caches data for 90 seconds so multiple users don't hit the limit."),
                      tags$li(tags$strong("Forecast Calibration:"), " Once at least 4 overlapping hours of ATMOS 41 and Open-Meteo data are loaded, the app automatically bias-corrects the temperature forecast and displays the RMSE on Today and Charts."),
                      tags$li(tags$strong("Soil Moisture & UV Display:"), " TEROS 12 water content is shown to 3 decimal places (e.g., ", tags$code("0.284 m³/m³"), ") with color-coded status bars (Dry &lt; 0.20, Moderate 0.20–0.35, Optimal 0.35–0.45, Wet ≥ 0.45) and auto-normalized to % in the Comfort & Status Gauges. The UV Index card matches the AQI display with a 0–12+ gradient line and live circular position marker."),
                      tags$li(tags$strong("Support & Contact:"), " Developer and Maintainer: ", tags$strong("Dr T. Mayooran"), " | Email: ", tags$a(href = "mailto:mayooran@eng.jfn.ac.lk", "mayooran@eng.jfn.ac.lk"))
                    )
                  )
                )
              ),
              fluidRow(
                column(12,
                  div(class = "metric-card", style = "border-left-color:#1b4de4; margin-bottom:16px;",
                    tags$h4(style = "margin-top:0; font-weight:700;", tags$i(class = "fa fa-map-marker-alt"), " 10. Multi-Location Support (Northern Province, Sri Lanka)"),
                    tags$p(style = "font-size:13px; line-height:1.6; margin-bottom:8px;",
                      "Use the compact ", tags$strong("Location"), " dropdown in the ", tags$strong("top-right corner of the header bar"), " (available on every tab) to switch between the live Ariviyal Nagar station and other major towns in the Northern Province:"),
                    tags$ul(style = "font-size:12.5px; line-height:1.7; padding-left:18px; margin-bottom:8px;",
                      tags$li(tags$strong("Ariviyal Nagar (Station) — Default:"), " Displays real-time ATMOS 41 Gen 2 & TEROS 12 sensor telemetry from ZENTRA Cloud (z6-22839) paired with the station-calibrated Open-Meteo forecast."),
                      tags$li(tags$strong("Other Northern Province Locations:"), " Select ", tags$strong("Kilinochchi, Jaffna, Point Pedro, Chavakachcheri, Mullaitivu, Vavuniya, or Mannar"), " to view live conditions, 24-hour forecast, 5-day outlook, UV Index, Air Quality Index (AQI), and centered Windy weather map via ", tags$strong("Open-Meteo"), "."),
                      tags$li(tags$strong("Source Badge & Caching:"), " A badge next to the dropdown indicates whether you are viewing ", tags$em("Live Station + Calibrated Forecast"), " or ", tags$em("Open-Meteo (coordinates)"), ". Each location is cached independently (20 min for forecasts, 30 min for UV/AQI) for fast switching.")
                    ),
                    tags$p(style = "font-size:12px; color:#5a6470; margin:0;",
                      tags$strong("Note:"), " Subsurface soil moisture (TEROS 12), Station Alerts, and Short-Term Return Levels are always sourced from the physical Ariviyal Nagar weather station.")
                  )
                )
              ),
              div(class = "section-kicker",
                  tags$span("STATION HARDWARE & SENSOR SPECIFICATIONS"),
                  tags$span("Official METER Group Devices")),
              fluidRow(
                column(6,
                  div(class = "metric-card", style = "border-left-color:#0ea5e9; margin-bottom:16px; height:100%;",
                    tags$div(style = "text-align:center; margin-bottom:12px;",
                      tags$img(
                        src = "https://metergroup.com/app/uploads/2022/12/ATMOS-41-carousel-1.jpg",
                        alt = "METER Group ATMOS 41 Gen 2 All-In-One Weather Station",
                        style = "width:100%; max-height:220px; object-fit:cover; border-radius:12px; border:1px solid rgba(148,163,184,0.25);"
                      )
                    ),
                    tags$h4(style = "margin:0 0 6px; font-weight:700;", "ATMOS 41 Gen 2 — All-In-One Weather Station"),
                    tags$div(style = "font-size:12px; color:#38bdf8; font-weight:600; margin-bottom:8px;", "Connected on Port 1 • METER Group"),
                    tags$p(style = "font-size:13px; line-height:1.55; margin-bottom:10px;",
                      "A research-grade, all-in-one weather station designed for dependable, low-maintenance atmospheric monitoring. ",
                      "It measures 12 weather variables in a single compact unit with no moving parts."),
                    tags$ul(style = "font-size:12.5px; line-height:1.65; padding-left:18px; margin-bottom:12px;",
                      tags$li(tags$strong("Measurements:"), " Air temperature, relative humidity, vapor pressure, barometric pressure, solar radiation, precipitation, wind speed & direction, wind gusts, lightning strike count & distance, and sensor tilt."),
                      tags$li(tags$strong("Base Price (Reference):"), " $2,305.00 (local base price per METER Group)."),
                      tags$li(tags$strong("Station Role:"), " Primary real-time telemetry and local bias-calibration reference for the Open-Meteo forecast.")
                    ),
                    tags$a(
                      href = "https://metergroup.com/products/atmos-41/",
                      target = "_blank", rel = "noopener noreferrer",
                      class = "btn btn-sm btn-info",
                      style = "border-radius:999px;",
                      tags$i(class = "fa fa-external-link-alt"), " View ATMOS 41 Gen 2 on METER Group"
                    )
                  )
                ),
                column(6,
                  div(class = "metric-card", style = "border-left-color:#8b5cf6; margin-bottom:16px; height:100%;",
                    tags$div(style = "text-align:center; margin-bottom:12px;",
                      tags$img(
                        src = "https://metergroup.com/app/uploads/2025/03/TEROS-12-carousel-2.jpg",
                        alt = "METER Group TEROS 12 Soil Moisture Sensor",
                        style = "width:100%; max-height:220px; object-fit:cover; border-radius:12px; border:1px solid rgba(148,163,184,0.25);"
                      )
                    ),
                    tags$h4(style = "margin:0 0 6px; font-weight:700;", "TEROS 12 — Soil Moisture, Temperature & EC"),
                    tags$div(style = "font-size:12px; color:#a78bfa; font-weight:600; margin-bottom:8px;", "Connected on Ports 2 (10 cm), 3 (20 cm) & 4 (30 cm) • METER Group"),
                    tags$p(style = "font-size:13px; line-height:1.55; margin-bottom:10px;",
                      "An advanced subsurface sensor measuring three critical soil parameters simultaneously across the root zone profile."),
                    tags$ul(style = "font-size:12.5px; line-height:1.65; padding-left:18px; margin-bottom:12px;",
                      tags$li(tags$strong("Measurements:"), " Volumetric Water Content (VWC, m³/m³), soil temperature (°C), and bulk Electrical Conductivity (EC)."),
                      tags$li(tags$strong("Base Price (Reference):"), " $271.00 (local base price per METER Group)."),
                      tags$li(tags$strong("Station Role:"), " Tracks vertical soil moisture dynamics at 10 cm, 20 cm, and 30 cm depths (displayed to 3 decimal places in the profile widget).")
                    ),
                    tags$a(
                      href = "https://metergroup.com/products/teros-12/",
                      target = "_blank", rel = "noopener noreferrer",
                      class = "btn btn-sm btn-info",
                      style = "border-radius:999px;",
                      tags$i(class = "fa fa-external-link-alt"), " View TEROS 12 on METER Group"
                    )
                  )
                )
              ),
              div(class = "section-kicker",
                  tags$span("TECHNICAL REFERENCE MANUAL • PDF"),
                  tags$span("Hybrid Station-Calibrated Forecasting")),
              fluidRow(
                column(12,
                  div(class = "metric-card", style = "border-left-color:#0284c7; margin-bottom:16px; padding:16px;",
                    div(style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:10px; margin-bottom:12px;",
                      tags$div(
                        tags$h4(style = "margin:0; font-weight:700;",
                          tags$i(class = "fa fa-file-pdf", style = "color:#ef4444; margin-right:6px;"),
                          "Technical Reference Manual"),
                        tags$span(style = "font-size:12px; color:#94a3b8;",
                          "Hybrid Station-Calibrated Short-Term Forecasting (PDF)")
                      ),
                      tags$div(style = "display:flex; gap:8px;",
                        tags$a(
                          href = "Hybrid%20Station-Calibrated%20Forecasting%20Technical%20Manual.pdf",
                          target = "_blank",
                          rel = "noopener noreferrer",
                          class = "btn btn-sm btn-info",
                          style = "border-radius:999px;",
                          tags$i(class = "fa fa-external-link-alt"), " Open PDF"
                        ),
                        tags$a(
                          href = "Hybrid%20Station-Calibrated%20Forecasting%20Technical%20Manual.pdf",
                          download = "Hybrid Station-Calibrated Forecasting Technical Manual.pdf",
                          class = "btn btn-sm btn-default",
                          style = "border-radius:999px;",
                          tags$i(class = "fa fa-download"), " Download"
                        )
                      )
                    ),
                    tags$iframe(
                      src = "Hybrid%20Station-Calibrated%20Forecasting%20Technical%20Manual.pdf",
                      style = "width:100%; height:720px; border:1px solid rgba(148,163,184,0.22); border-radius:12px; background:#0f172a;",
                      loading = "lazy"
                    ),
                    tags$p(style = "font-size:11.5px; color:#94a3b8; margin:8px 0 0;",
                      "Note: On some mobile browsers that do not display inline PDFs, tap ",
                      tags$strong("Open PDF"), " or ", tags$strong("Download"), " above.")
                  )
                )
              ),
              div(class = "dev-footer",
                  "Developer and Maintainer: Dr T. Mayooran | Email: mayooran@eng.jfn.ac.lk")
      ),
      
      # ---------- SETTINGS ----------
      tabItem("config",
              fluidRow(
                box(title = "Connection & API Key", width = 6, status = "primary", solidHeader = TRUE,
                    passwordInput("api_key_input", "ZENTRA API Key (loaded from .Renviron if set)",
                                  value = Sys.getenv("ZENTRACLOUD_API_KEY")),
                    actionButton("save_key", "Apply API Key", icon = icon("key"), class = "btn-primary"),
                    hr(),
                    selectInput("device_id", "Device",
                                choices = c("Ariviyal Nagar (z6-22839)" = "z6-22839"),
                                selected = "z6-22839"),
                    actionButton("discover_devices", "Discover Other Devices", icon = icon("search"), class = "btn-default"),
                    br(), br(),
                    numericInput("hours", "History & Calibration window (hours)",
                                 value = 72, min = 12, max = 720),
                    numericInput("refresh_sec", "Auto-refresh (seconds)",
                                 value = 300, min = 120, max = 3600, step = 60),
                    actionButton("refresh_now", "Refresh Now",
                                 icon = icon("sync"), class = "btn-success btn-lg")
                ),
                box(title = "Forecast Calibration & App Info", width = 6, status = "primary", solidHeader = TRUE,
                    verbatimTextOutput("api_status"),
                    hr(),
                    uiOutput("calibration_summary_box"),
                    hr(),
                    p(style = "color: var(--text-muted); font-size: 13px;",
                      "Developer and Maintainer: Dr T. Mayooran | Email: mayooran@eng.jfn.ac.lk")
                )
              )
      )
    ),
    mobile_nav_bar()
  )
)

# ---- Server ----
server <- function(input, output, session) {

  # Handle PWA shortcut URL parameters (?tab=dash|charts|analytics|raw|team|config)
  observe({
    query <- parseQueryString(session$clientData$url_search)
    if (!is.null(query$tab) && query$tab %in% c("dash", "charts", "analytics", "raw", "team", "manual", "config")) {
      updateTabItems(session, "tabs", selected = query$tab)
    }
  })
  
  empty_readings <- function() {
    tibble(
      device_id   = character(),
      datetime    = as.POSIXct(character(), tz = "UTC"),
      timestamp   = numeric(),
      port_num    = integer(),
      sensor_name = character(),
      measurement = character(),
      value       = numeric(),
      unit        = character(),
      error_code  = integer()
    )
  }
  
  # ---- Selected Northern Province Location Reactive ----
  active_loc <- reactive({
    sel <- input$selected_location
    if (is.null(sel) || !(sel %in% names(NP_LOCATIONS))) {
      sel <- "Ariviyal Nagar (Station)"
    }
    info <- NP_LOCATIONS[[sel]]
    info$key <- sel
    info
  })

  output$location_source_badge <- renderUI({
    loc <- active_loc()
    if (isTRUE(loc$is_station)) {
      tags$span(style = "font-size:11.5px; font-weight:700; color:#16a34a; background:#f0fdf4; border:1px solid #bbf7d0; border-radius:999px; padding:4px 10px;",
                tags$i(class = "fa fa-broadcast-tower"), " Live Station + Calibrated Forecast")
    } else {
      tags$span(style = "font-size:11.5px; font-weight:700; color:#1b4de4; background:#edf2ff; border:1px solid #bfdbfe; border-radius:999px; padding:4px 10px;",
                tags$i(class = "fa fa-globe-asia"), sprintf(" Open-Meteo (%.4f°N, %.4f°E)", loc$lat, loc$lon))
    }
  })

  # Active forecast: calibrated station forecast for Ariviyal Nagar, Open-Meteo for other NP locations
  active_forecast <- reactive({
    loc <- active_loc()
    if (isTRUE(loc$is_station)) {
      forecast_val()
    } else {
      fetch_om_location_forecast(loc$lat, loc$lon, loc$key)
    }
  })

  readings     <- reactiveVal(empty_readings())
  forecast_val <- reactiveVal(NULL)
  devices      <- reactiveVal(tibble())
  last_updated <- reactiveVal(NULL)
  fetch_status <- reactiveVal("loading")
  fetch_error  <- reactiveVal(NULL)
  
  # Radar reactive state
  radar_data    <- reactiveVal(NULL)
  radar_playing <- reactiveVal(TRUE)
  radar_index   <- reactiveVal(1L)
  
  has_data <- function(df) !is.null(df) && nrow(df) > 0
  
  safe_valid <- function(df) {
    if (!has_data(df)) return(df)
    if ("error_code" %in% names(df)) df |> filter(error_code == 0) else df
  }

  # ---- Port Mapping Helper ----
  # Port 1: ATMOS 41 Gen 2 | Port 2: TEROS 12 (10 cm) | Port 3: TEROS 12 (20 cm) | Port 4: TEROS 12 (30 cm)
  port_label <- function(port_num) {
    dplyr::case_when(
      port_num == 1 ~ "Port 1: ATMOS 41 Gen 2",
      port_num == 2 ~ "Port 2: TEROS 12 (10 cm)",
      port_num == 3 ~ "Port 3: TEROS 12 (20 cm)",
      port_num == 4 ~ "Port 4: TEROS 12 (30 cm)",
      TRUE          ~ paste("Port", port_num)
    )
  }
  
  # ---- Load devices only when requested ----
  load_devices <- function() {
    tryCatch({
      devs <- fetch_devices()
      devices(devs)
      updateSelectInput(session, "device_id",
                        choices = setNames(devs$device_id, devs$name %||% devs$device_id),
                        selected = devs$device_id[1])
      fetch_error(NULL)
    }, error = function(e) {
      fetch_error(paste("Could not load devices:", conditionMessage(e)))
      fetch_status("error")
    })
  }
  
  observeEvent(input$discover_devices, {
    load_devices()
  })
  
  observeEvent(input$save_key, {
    req(nzchar(trimws(input$api_key_input)))
    zc_set_key(trimws(input$api_key_input))
    .zentra_cache$fetched_at <- as.POSIXct(0, origin = "1970-01-01")
    do_fetch(force = TRUE)
  })
  
  # ---- Fetch RainViewer Radar Frames (cached 10 minutes) ----
  do_fetch_radar <- function(force = FALSE) {
    r_age <- as.numeric(difftime(Sys.time(), .zentra_cache$radar_at, units = "secs"))
    if (!force && r_age < 600 && !is.null(.zentra_cache$radar)) {
      radar_data(.zentra_cache$radar)
      radar_index(length(.zentra_cache$radar$frames))
      return(invisible(NULL))
    }
    dat <- fetch_radar_frames()
    if (!is.null(dat) && length(dat$frames) > 0) {
      .zentra_cache$radar    <- dat
      .zentra_cache$radar_at <- Sys.time()
      radar_data(dat)
      radar_index(length(dat$frames))
    }
  }
  
  observe({
    invalidateLater(10 * 60 * 1000, session)
    do_fetch_radar(force = FALSE)
  })
  
  observeEvent(input$radar_refresh, {
    do_fetch_radar(force = TRUE)
  })
  
  observeEvent(input$radar_play, {
    new_state <- !radar_playing()
    radar_playing(new_state)
    updateActionButton(
      session, "radar_play",
      label = if (new_state) "Pause" else "Play",
      icon  = icon(if (new_state) "pause" else "play")
    )
  })
  
  # ---- Animated Live Weather Pattern (Windy Embed, No API Key Required) ----
  output$home_weather_pattern_ui <- renderUI({
    overlay <- if (is.null(input$windy_overlay)) "rain" else input$windy_overlay
    embed_url <- sprintf(
      paste0(
        "https://embed.windy.com/embed2.html?",
        "lat=%.4f&lon=%.4f&detailLat=%.4f&detailLon=%.4f",
        "&width=650&height=420&zoom=7&level=surface",
        "&overlay=%s&product=ecmwf&menu=&message=true",
        "&marker=true&calendar=now&pressure=&type=map",
        "&location=coordinates&detail=&metricWind=km%%2Fh",
        "&metricTemp=%%C2%%B0C&radarRange=-1"
      ),
      active_loc()$lat, active_loc()$lon, active_loc()$lat, active_loc()$lon, overlay
    )
    tags$iframe(
      src = embed_url,
      style = "width:100%; height:420px; border:0; display:block;",
      loading = "lazy",
      allowfullscreen = "true"
    )
  })

  # ---- Base Leaflet Radar Map (OpenStreetMap + Esri Satellite, No API Key Required) ----
  output$home_radar_map <- leaflet::renderLeaflet({
    leaflet::leaflet(options = leaflet::leafletOptions(zoomControl = TRUE)) |>
      leaflet::addTiles(
        urlTemplate = "https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",
        attribution = '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> | Weather data by <a href="https://www.rainviewer.com/">RainViewer</a>',
        group = "Street"
      ) |>
      leaflet::addProviderTiles(leaflet::providers$Esri.WorldImagery, group = "Satellite") |>
      leaflet::addLayersControl(
        baseGroups = c("Street", "Satellite"),
        options = leaflet::layersControlOptions(collapsed = TRUE)
      ) |>
      leaflet::setView(lng = STATION_LON, lat = STATION_LAT, zoom = 7) |>
      leaflet::addCircleMarkers(
        lng = STATION_LON,
        lat = STATION_LAT,
        radius = 8,
        color = "#ffffff",
        weight = 2,
        fillColor = "#0ea5e9",
        fillOpacity = 0.95,
        popup = paste0(
          "<div style='color:#0f172a; font-family:Inter,sans-serif;'>",
          "<b>Ariviyal Nagar Weather Station</b><br>",
          "ATMOS 41 Gen 2 (z6-22839)<br>",
          sprintf("Lat: %.4f°N, Lon: %.4f°E", STATION_LAT, STATION_LON),
          "</div>"
        )
      ) |>
      leaflet::addCircleMarkers(
        lng = STATION_LON,
        lat = STATION_LAT,
        radius = 18,
        color = "#38bdf8",
        weight = 2,
        fillColor = "#38bdf8",
        fillOpacity = 0.18
      )
  })
  
  observeEvent(input$radar_center, {
    leaflet::leafletProxy("home_radar_map") |>
      leaflet::flyTo(lng = STATION_LON, lat = STATION_LAT, zoom = 7)
  })
  
  # Animation loop (advances every 750ms when playing)
  observe({
    req(radar_playing())
    dat <- radar_data()
    req(!is.null(dat), length(dat$frames) > 0)
    invalidateLater(750, session)
    isolate({
      nxt <- radar_index() + 1L
      if (nxt > length(dat$frames)) nxt <- 1L
      radar_index(nxt)
    })
  })
  
  # Update RainViewer radar tile overlay for current frame
  observe({
    dat <- radar_data()
    idx <- radar_index()
    req(!is.null(dat), length(dat$frames) >= idx)
    frame <- dat$frames[[idx]]
    tile_url <- paste0(dat$host, frame$path, "/256/{z}/{x}/{y}/2/1_1.png")
    
    leaflet::leafletProxy("home_radar_map") |>
      leaflet::removeTiles(layerId = "radar_layer") |>
      leaflet::addTiles(
        urlTemplate = tile_url,
        layerId = "radar_layer",
        options = leaflet::tileOptions(
          opacity = 0.65,
          zIndex = 400,
          maxNativeZoom = 7,
          maxZoom = 18
        )
      )
    
    updateSliderInput(session, "radar_frame_slider", value = idx)
  })
  
  output$radar_slider_ui <- renderUI({
    dat <- radar_data()
    req(!is.null(dat), length(dat$frames) > 0)
    sliderInput(
      "radar_frame_slider", label = NULL,
      min = 1, max = length(dat$frames),
      value = isolate(radar_index()),
      step = 1, ticks = FALSE, width = "100%"
    )
  })
  
  observeEvent(input$radar_frame_slider, {
    req(input$radar_frame_slider)
    radar_index(as.integer(input$radar_frame_slider))
  }, ignoreInit = TRUE)
  
  output$radar_time_label <- renderText({
    dat <- radar_data()
    idx <- radar_index()
    if (is.null(dat) || length(dat$frames) < idx) return("Loading radar...")
    frame <- dat$frames[[idx]]
    ts <- format(as.POSIXct(frame$time, origin = "1970-01-01", tz = TZ_DISPLAY), "%b %d, %H:%M")
    paste0(frame$type, " · ", ts)
  })
  
  # ---- Fetch Station-Calibrated Forecast (cached 20 minutes) ----
  do_fetch_forecast <- function(zentra_df = .zentra_cache$df, force = FALSE) {
    fc_age <- as.numeric(difftime(Sys.time(), .zentra_cache$forecast_at, units = "secs"))
    if (!force && fc_age < 1200 && !is.null(.zentra_cache$forecast)) {
      forecast_val(.zentra_cache$forecast)
      return(invisible(NULL))
    }
    fc <- fetch_calibrated_forecast(zentra_df = zentra_df)
    if (!is.null(fc)) {
      .zentra_cache$forecast    <- fc
      .zentra_cache$forecast_at <- Sys.time()
      forecast_val(fc)
    }
  }
  
  # ---- Seed from global cache on reconnect ----
  observe({
    if (!is.null(.zentra_cache$df) && nrow(.zentra_cache$df) > 0) {
      readings(.zentra_cache$df)
      last_updated(with_tz(.zentra_cache$fetched_at, tzone = TZ_DISPLAY))
      fetch_status("live")
    }
    do_fetch_forecast(zentra_df = .zentra_cache$df)
  })
  
  # ---- Fetch ZENTRA readings with 90s cache & rate-limit protection ----
  do_fetch <- function(force = FALSE) {
    req(input$device_id, input$hours)
    
    age_sec <- as.numeric(difftime(Sys.time(), .zentra_cache$fetched_at, units = "secs"))
    same_query <- identical(input$device_id, .zentra_cache$device_id) &&
      identical(input$hours, .zentra_cache$hours)
    
    if (!force && same_query && age_sec < 90 && !is.null(.zentra_cache$df)) {
      readings(.zentra_cache$df)
      last_updated(with_tz(.zentra_cache$fetched_at, tzone = TZ_DISPLAY))
      fetch_status("live")
      do_fetch_forecast(zentra_df = .zentra_cache$df, force = FALSE)
      return(invisible(NULL))
    }
    
    fetch_status("loading")
    fetch_error(NULL)
    .zentra_cache$fetched_at <- Sys.time()
    
    tryCatch({
      df <- fetch_readings(input$device_id, hours = input$hours)
      if (!has_data(df)) {
        fetch_error("API returned no readings for this window.")
        fetch_status("error")
        do_fetch_forecast(zentra_df = .zentra_cache$df, force = force)
        return()
      }
      .zentra_cache$df        <- df
      .zentra_cache$device_id <- input$device_id
      .zentra_cache$hours     <- input$hours
      readings(df)
      last_updated(now(tzone = TZ_DISPLAY))
      fetch_status("live")
      # Recalibrate forecast with newly arrived ATMOS 41 observations
      do_fetch_forecast(zentra_df = df, force = TRUE)
    }, error = function(e) {
      msg <- conditionMessage(e)
      if (grepl("429|rate limit", msg, ignore.case = TRUE)) {
        fetch_error("ZENTRA Cloud rate limit (~1 request/min). Auto-retrying on next cycle — showing cached data if available.")
      } else {
        fetch_error(msg)
      }
      fetch_status("error")
      do_fetch_forecast(zentra_df = .zentra_cache$df, force = FALSE)
    })
  }
  
  observeEvent(input$refresh_now, {
    age_sec <- as.numeric(difftime(Sys.time(), .zentra_cache$fetched_at, units = "secs"))
    if (age_sec < 65) {
      wait_s <- ceiling(65 - age_sec)
      fetch_error(sprintf("Please wait %ds before refreshing again (ZENTRA Cloud allows 1 request/min).", wait_s))
      return()
    }
    do_fetch(force = TRUE)
  }, ignoreInit = TRUE)
  
  observe({
    req(input$refresh_sec)
    invalidateLater(max(input$refresh_sec, 120) * 1000)
    do_fetch()
  })
  
  # ---- Colombo-converted readings ----
  readings_c <- reactive({
    df <- readings()
    if (!has_data(df)) return(df)
    df |> mutate(datetime = to_colombo(datetime))
  })
  
  # ---- Status badge ----
  output$status_ui <- renderUI({
    status <- fetch_status()
    labels <- c(live = "LIVE", error = "ERROR", loading = "LOADING")
    div(class = paste0("status-badge status-", status),
        tags$span(class = "status-dot"),
        tags$span(class = "status-text", labels[[status]]),
        if (!is.null(last_updated()))
          tags$span(class = "status-updated", format(last_updated(), "%H:%M:%S"))
    )
  })
  
  output$error_banner <- renderUI({
    err <- fetch_error()
    if (is.null(err)) return(NULL)
    div(class = "error-banner",
        tags$i(class = "fa fa-exclamation-triangle"),
        tags$div(tags$strong("Connection issue: "), err))
  })
  
  output$cal_badge_ui <- renderUI({
    fc <- forecast_val()
    if (!is.null(fc) && isTRUE(fc$is_calibrated)) {
      tags$span(class = "cal-badge",
                sprintf("ATMOS 41 Calibrated (RMSE %.2f°C)", fc$calibration_rmse))
    } else {
      tags$span("Open-Meteo NWP")
    }
  })
  
  # ---- "Right Now" Card ----
  output$now_card_ui <- renderUI({
    loc <- active_loc()
    if (!isTRUE(loc$is_station)) {
      fc_loc <- active_forecast()
      if (is.null(fc_loc) || is.null(fc_loc$current)) {
        return(div(class = "now-card",
                   div(class = "now-condition", paste("Loading Open-Meteo data for", loc$name, "…")),
                   div(class = "now-realfeel", "Please wait a moment.")))
      }
      cur <- fc_loc$current
      temp <- as.numeric(cur$temperature_2m %||% NA_real_)
      hum  <- as.numeric(cur$relative_humidity_2m %||% NA_real_)
      fl   <- as.numeric(cur$apparent_temperature %||% calc_feels_like(temp, hum))
      wspd <- as.numeric(cur$wind_speed_10m %||% NA_real_)
      prcp <- as.numeric(cur$precipitation %||% 0)
      sky  <- wmo_info(cur$weather_code %||% 0)
      uv_d <- fetch_uv_index_loc(loc$lat, loc$lon, loc$key)
      uv_n <- if (!is.null(uv_d) && !is.null(uv_d$current$uv_index)) as.numeric(uv_d$current$uv_index) else NA_real_
      uv_m <- uv_info(uv_n)
      return(div(class = "now-card",
                 div(class = "now-top",
                     div(
                       div(style = "font-size:12px; font-weight:700; opacity:0.9; margin-bottom:4px;",
                           paste0(loc$name, " • Northern Province (Open-Meteo)")),
                       div(class = "now-temp-row",
                           span(class = "now-big-temp", if (is.na(temp)) "—" else sprintf("%.1f", temp)),
                           span(class = "now-deg", "°C")
                       ),
                       div(class = "now-realfeel",
                           "Feels Like ", tags$strong(if (is.na(fl)) "—" else sprintf("%.1f°", fl)))
                     ),
                     div(class = "now-icon-wrap",
                         div(class = "now-weather-icon", style = paste0("color:", sky$color),
                             tags$i(class = paste("fa", sky$icon))),
                         div(class = "now-condition", sky$label)
                     )
                 ),
                 div(class = "now-subtext",
                     if (!is.na(hum))  tags$span(class = "summary-pill", sprintf("Humidity: %.0f%%", hum)),
                     if (!is.na(wspd)) tags$span(class = "summary-pill", sprintf("Wind: %.1f km/h", wspd)),
                     tags$span(class = "summary-pill", sprintf("Rain: %.1f mm", prcp)),
                     if (!is.na(uv_n)) tags$span(class = "summary-pill", sprintf("UV: %.1f (%s)", uv_n, uv_m$level))
                 )
      ))
    }

    df <- safe_valid(readings_c())
    fc <- forecast_val()
    
    if (!has_data(df)) {
      return(div(class = "now-card",
                 div(class = "now-condition", "Connecting to Ariviyal Nagar Station…"),
                 div(class = "now-realfeel", "Loading real-time ATMOS 41 Gen 2 telemetry.")))
    }
    
    latest_by_m <- df |>
      group_by(measurement) |>
      slice_max(datetime, n = 1, with_ties = FALSE) |>
      ungroup()
    
    get_val <- function(m) {
      row <- latest_by_m |> filter(measurement == m)
      if (nrow(row) == 0) NA_real_ else row$value[1]
    }
    
    temp  <- get_val("Air Temperature")
    hum   <- get_val("Relative Humidity")
    vwc   <- get_val("Water Content")
    solar <- get_val("Solar Radiation")
    latest_ts <- max(latest_by_m$datetime, na.rm = TRUE)
    
    fl <- calc_feels_like(temp, hum)
    
    sky <- list(label = "Warm & Fair", icon = "fa-cloud-sun", color = "#38bdf8")
    if (!is.null(fc) && !is.null(fc$hourly)) {
      h_times <- ymd_hm(fc$hourly$time, tz = TZ_DISPLAY)
      idx_now <- which.min(abs(difftime(h_times, now(tzone = TZ_DISPLAY), units = "mins")))
      if (length(idx_now) == 1 && !is.na(idx_now)) {
        sky <- wmo_info(fc$hourly$weather_code[idx_now])
      }
    }
    
    recent_24h <- df |> filter(measurement == "Air Temperature", datetime >= latest_ts - hours(24))
    range_txt <- if (nrow(recent_24h) > 0) {
      sprintf("24h: %.0f° / %.0f°", max(recent_24h$value, na.rm = TRUE), min(recent_24h$value, na.rm = TRUE))
    } else NULL
    
    hum_txt  <- if (!is.na(hum))  sprintf("Humidity: %.0f%%", hum) else NULL
    soil_txt <- if (!is.na(vwc))  sprintf("Soil VWC: %.1f%%", vwc) else NULL
    sol_txt  <- if (!is.na(solar)) sprintf("Solar: %.0f W/m²", solar) else NULL
    uv_dat   <- fetch_uv_index()
    uv_now   <- if (!is.null(uv_dat) && !is.null(uv_dat$current$uv_index)) as.numeric(uv_dat$current$uv_index) else if (!is.na(solar)) round(solar / 95, 1) else NA_real_
    uv_meta  <- uv_info(uv_now)
    uv_txt   <- if (!is.na(uv_now)) sprintf("UV: %.1f (%s)", uv_now, uv_meta$level) else NULL
    
    lbl_low <- tolower(sky$label %||% "")
    wx_anim <- if (grepl("thunder|storm", lbl_low)) {
      div(class = "wx-anim-bg",
          div(class = "wx-cloud c1"),
          div(class = "wx-cloud c2"),
          div(class = "wx-rain-layer"),
          div(class = "wx-storm-flash"))
    } else if (grepl("rain|shower|drizzle", lbl_low)) {
      div(class = "wx-anim-bg",
          div(class = "wx-cloud c1"),
          div(class = "wx-rain-layer"))
    } else if (grepl("clear|sun", lbl_low)) {
      div(class = "wx-anim-bg",
          div(class = "wx-sun-glow"))
    } else {
      div(class = "wx-anim-bg",
          div(class = "wx-sun-glow", style = "opacity:0.45;"),
          div(class = "wx-cloud c1"),
          div(class = "wx-cloud c2"),
          div(class = "wx-cloud c3"))
    }

    div(class = "now-card",
        wx_anim,
        div(class = "now-top",
            div(
              div(class = "now-temp-row",
                  span(class = "now-big-temp", if (is.na(temp)) "—" else sprintf("%.1f", temp)),
                  span(class = "now-deg", "°C")
              ),
              div(class = "now-realfeel",
                  "Feels Like ", tags$strong(if (is.na(fl)) "—" else sprintf("%.1f°", fl)),
                  span(style = "margin-left:10px;", sprintf("• Updated %s", format(latest_ts, "%I:%M %p")))
              )
            ),
            div(class = "now-icon-wrap",
                div(class = "now-weather-icon", style = paste0("color:", sky$color),
                    tags$i(class = paste("fa", sky$icon))),
                div(class = "now-condition", sky$label)
            )
        ),
        div(class = "now-subtext",
            if (!is.null(range_txt)) tags$span(class = "summary-pill", range_txt),
            if (!is.null(hum_txt))   tags$span(class = "summary-pill", hum_txt),
            if (!is.null(soil_txt))  tags$span(class = "summary-pill", soil_txt),
            if (!is.null(sol_txt))   tags$span(class = "summary-pill", sol_txt),
            if (!is.null(uv_txt))    tags$span(class = "summary-pill", style = sprintf("border-color:%s; color:%s;", uv_meta$color, uv_meta$color), uv_txt)
        )
    )
  })
  
  # ---- 24-Hour Horizontal Strip ----
  output$hourly_forecast_ui <- renderUI({
    fc <- active_forecast()
    if (is.null(fc) || is.null(fc$hourly)) {
      return(div(class = "hourly-strip",
                 div(class = "hourly-pill", style = "min-width: 180px;",
                     div(class = "hourly-time", "Calibrating forecast…"))))
    }
    
    h_times <- ymd_hm(fc$hourly$time, tz = TZ_DISPLAY)
    now_col <- now(tzone = TZ_DISPLAY)
    start_idx <- which(h_times >= now_col - hours(1))[1]
    if (is.na(start_idx)) start_idx <- 1
    end_idx <- min(start_idx + 23, length(h_times))
    idxs <- seq(start_idx, end_idx)
    
    pills <- lapply(seq_along(idxs), function(k) {
      i <- idxs[k]
      info <- wmo_info(fc$hourly$weather_code[i])
      pop  <- fc$hourly$precipitation_probability[i] %||% 0
      t_lbl <- if (k == 1) "Now" else format(h_times[i], "%I %p")
      t_lbl <- sub("^0", "", t_lbl)
      
      div(class = paste("hourly-pill", if (k == 1) "is-now" else ""),
          div(class = "hourly-time", t_lbl),
          div(class = "hourly-icon", style = paste0("color:", info$color),
              tags$i(class = paste("fa", info$icon))),
          div(class = "hourly-temp", sprintf("%.1f°", fc$hourly$temperature_2m[i])),
          div(class = "hourly-rain",
              tags$i(class = "fa fa-tint", style = "font-size:9px; margin-right:2px;"),
              sprintf("%d%%", round(pop)))
      )
    })
    
    div(class = "hourly-strip", pills)
  })
  
  # ---- 5-Day Outlook Card ----
  output$daily_forecast_ui <- renderUI({
    fc <- active_forecast()
    if (is.null(fc) || is.null(fc$daily)) {
      return(div(class = "daily-card", p(style = "color:var(--text-muted); margin:10px 0;", "5-day outlook unavailable.")))
    }
    
    today_col <- as.Date(now(tzone = TZ_DISPLAY))
    all_dates <- as.Date(fc$daily$time)
    keep_idx  <- which(all_dates >= today_col)
    if (length(keep_idx) == 0) keep_idx <- seq_along(all_dates)
    keep_idx  <- head(keep_idx, 5)
    
    d_dates <- all_dates[keep_idx]
    t_mins  <- fc$daily$temperature_2m_min[keep_idx]
    t_maxs  <- fc$daily$temperature_2m_max[keep_idx]
    w_codes <- fc$daily$weather_code[keep_idx]
    pops    <- fc$daily$precipitation_probability_max[keep_idx]
    
    week_lo <- min(t_mins, na.rm = TRUE)
    week_hi <- max(t_maxs, na.rm = TRUE)
    span_t  <- max(week_hi - week_lo, 1)
    
    rows <- lapply(seq_along(d_dates), function(i) {
      info <- wmo_info(w_codes[i])
      day_lbl <- if (d_dates[i] == today_col) "Today" else format(d_dates[i], "%a")
      left_pct  <- round(((t_mins[i] - week_lo) / span_t) * 100, 1)
      width_pct <- max(round(((t_maxs[i] - t_mins[i]) / span_t) * 100, 1), 8)
      
      div(class = "daily-row",
          div(class = "daily-day", day_lbl),
          div(class = "daily-cond",
              tags$i(class = paste("fa", info$icon), style = paste0("color:", info$color, "; font-size:16px; width:20px;")),
              span(class = "daily-cond-text", info$label)),
          div(class = "daily-rain",
              tags$i(class = "fa fa-tint", style = "font-size:10px; margin-right:2px;"),
              sprintf("%d%%", round(pops[i] %||% 0))),
          div(class = "daily-range-wrap",
              span(class = "daily-lo", sprintf("%.0f°", t_mins[i])),
              div(class = "daily-bar-bg",
                  div(class = "daily-bar-fill",
                      style = sprintf("left:%s%%; width:%s%%;", left_pct, width_pct))),
              span(class = "daily-hi", sprintf("%.0f°", t_maxs[i]))
          )
      )
    })
    
    div(class = "daily-card", rows)
  })
  
  # ---- UV Index & Sun Protection Card ----
  output$uv_index_card_ui <- renderUI({
    df <- safe_valid(readings_c())
    solar <- NA_real_
    if (has_data(df)) {
      sd_df <- df |> filter(measurement == "Solar Radiation", port_num == 1) |> slice_max(datetime, n = 1, with_ties = FALSE)
      if (nrow(sd_df) > 0) solar <- sd_df$value[1]
    }
    loc_u <- active_loc()
    uv_dat <- fetch_uv_index_loc(loc_u$lat, loc_u$lon, loc_u$key)
    aq_dat <- fetch_air_quality_loc(loc_u$lat, loc_u$lon, loc_u$key)
    us_aqi <- if (!is.null(aq_dat) && !is.null(aq_dat$current$us_aqi)) as.numeric(aq_dat$current$us_aqi) else NA_real_
    aq_meta <- aqi_info(us_aqi)
    is_api <- !is.null(uv_dat) && !is.null(uv_dat$current$uv_index)
    uv_val <- if (is_api) {
      as.numeric(uv_dat$current$uv_index)
    } else if (!is.na(solar)) {
      round(solar / 95, 1)
    } else {
      NA_real_
    }
    uv_max <- if (!is.null(uv_dat) && !is.null(uv_dat$daily$uv_index_max) && length(uv_dat$daily$uv_index_max) > 0) {
      as.numeric(uv_dat$daily$uv_index_max[1])
    } else {
      NA_real_
    }
    info <- uv_info(uv_val)
    pos_pct <- if (is.na(uv_val)) 0 else min(max((uv_val / 12) * 100, 2), 98)

    div(class = "uv-card",
        div(style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:10px;",
            div(style = "display:flex; align-items:baseline; gap:10px; flex-wrap:wrap;",
                span(style = "font-size:32px; font-weight:800; color:#f8fafc; font-variant-numeric:tabular-nums;",
                     if (is.na(uv_val)) "—" else sprintf("%.1f", uv_val)),
                span(class = "activity-badge",
                     style = sprintf("background:%s; color:%s; border:1px solid %s;", info$bg, info$color, info$color),
                     info$level),
                if (!is.na(uv_max)) span(style = "font-size:12px; color:#94a3b8;", sprintf("Today's Max: %.1f", uv_max)),
                if (!is.na(us_aqi)) {
                  span(class = "activity-badge",
                       style = sprintf("background:%s; color:%s; border:1px solid %s; margin-left:4px;", aq_meta$bg, aq_meta$color, aq_meta$color),
                       sprintf("AQI: %.0f (%s)", us_aqi, aq_meta$level))
                }
            ),
            span(style = "font-size:11px; color:#94a3b8;",
                 if (is_api) "Source: Open-Meteo UV & AQI" else "Est. from ATMOS 41 Solar Radiation")
        ),
        div(class = "uv-bar-track",
            div(class = "uv-bar-marker", style = sprintf("left:%.1f%%;", pos_pct))
        ),
        div(style = "display:flex; justify-content:space-between; font-size:10.5px; color:#94a3b8; margin-bottom:8px;",
            span("0 Low"), span("3 Moderate"), span("6 High"), span("8 Very High"), span("11+ Extreme")),
        tags$p(style = "font-size:12.5px; color:#cbd5e1; margin:0;", info$advice)
    )
  })

  # ---- Air Quality & Pollution Index Card (Open-Meteo Air Quality API) ----
  output$aqi_card_ui <- renderUI({
    loc_a <- active_loc()
    aq <- fetch_air_quality_loc(loc_a$lat, loc_a$lon, loc_a$key)
    if (is.null(aq) || is.null(aq$current)) {
      return(div(class = "aqi-card",
                 tags$p(style = "margin:0; color:#5a6470; font-size:13px;",
                        "Air Quality data is currently unavailable. Will retry automatically.")))
    }
    cur <- aq$current
    us_aqi <- as.numeric(cur$us_aqi %||% NA_real_)
    eu_aqi <- as.numeric(cur$european_aqi %||% NA_real_)
    info   <- aqi_info(us_aqi)
    pos_pct <- if (is.na(us_aqi)) 0 else min(max((us_aqi / 300) * 100, 2), 98)

    fmt_p <- function(v, unit = "µg/m³") {
      if (is.null(v) || is.na(as.numeric(v))) "—" else sprintf("%.1f %s", as.numeric(v), unit)
    }

    div(class = "aqi-card",
        div(style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:10px;",
            div(style = "display:flex; align-items:baseline; gap:10px;",
                span(style = "font-size:32px; font-weight:800; color:#f8fafc; font-variant-numeric:tabular-nums;",
                     if (is.na(us_aqi)) "—" else sprintf("%.0f", us_aqi)),
                span(style = "font-size:12px; font-weight:700; color:#94a3b8;", "US AQI"),
                span(class = "activity-badge",
                     style = sprintf("background:%s; color:%s; border:1px solid %s;", info$bg, info$color, info$color),
                     info$level),
                if (!is.na(eu_aqi)) span(style = "font-size:12px; color:#94a3b8;", sprintf("EU AQI: %.0f", eu_aqi))
            ),
            span(style = "font-size:11px; color:#94a3b8;", "Source: Open-Meteo / CAMS (CC BY 4.0)")
        ),
        div(class = "aqi-bar-track",
            div(class = "aqi-bar-marker", style = sprintf("left:%.1f%%;", pos_pct))
        ),
        div(style = "display:flex; justify-content:space-between; font-size:10.5px; color:#94a3b8; margin-bottom:8px;",
            span("0 Good"), span("51 Mod"), span("101 Sens."), span("151 Unhealthy"), span("201+ V. Unhealthy")),
        tags$p(style = "font-size:12.5px; color:#cbd5e1; margin:0;", info$advice),
        div(class = "aqi-pollutants",
            div(class = "aqi-pill", div(class = "aqi-pill-lbl", "PM2.5"), div(class = "aqi-pill-val", fmt_p(cur$pm2_5))),
            div(class = "aqi-pill", div(class = "aqi-pill-lbl", "PM10"),  div(class = "aqi-pill-val", fmt_p(cur$pm10))),
            div(class = "aqi-pill", div(class = "aqi-pill-lbl", "O₃"),    div(class = "aqi-pill-val", fmt_p(cur$ozone))),
            div(class = "aqi-pill", div(class = "aqi-pill-lbl", "NO₂"),   div(class = "aqi-pill-val", fmt_p(cur$nitrogen_dioxide))),
            div(class = "aqi-pill", div(class = "aqi-pill-lbl", "SO₂"),   div(class = "aqi-pill-val", fmt_p(cur$sulphur_dioxide))),
            div(class = "aqi-pill", div(class = "aqi-pill-lbl", "CO"),    div(class = "aqi-pill-val", fmt_p(cur$carbon_monoxide)))
        )
    )
  })

  # ---- Station Weather Alerts & Advisories (100% Station Data: ATMOS 41 + TEROS 12 + UV) ----
  output$station_alerts_ui <- renderUI({
    df <- safe_valid(readings_c())
    if (!has_data(df)) {
      return(div(class = "alert-card lvl-info",
                 div(class = "alert-msg", "Waiting for live ATMOS 41 & TEROS 12 telemetry to evaluate alerts…")))
    }

    get_latest <- function(m, port = NULL) {
      d <- df |> filter(measurement == m)
      if (!is.null(port)) d <- d |> filter(port_num == port)
      d <- d |> slice_max(datetime, n = 1, with_ties = FALSE)
      if (nrow(d) == 0) NA_real_ else d$value[1]
    }
    get_recent_max <- function(m, port = 1, hrs = 3) {
      d <- df |> filter(measurement == m)
      if (!is.null(port)) d <- d |> filter(port_num == port)
      if (nrow(d) == 0) return(NA_real_)
      latest_ts <- max(d$datetime, na.rm = TRUE)
      sub <- d |> filter(datetime >= latest_ts - hours(hrs))
      if (nrow(sub) == 0) NA_real_ else max(sub$value, na.rm = TRUE)
    }
    get_recent_delta <- function(m, port = 1, hrs = 3) {
      d <- df |> filter(measurement == m)
      if (!is.null(port)) d <- d |> filter(port_num == port)
      if (nrow(d) < 2) return(NA_real_)
      latest <- d |> slice_max(datetime, n = 1, with_ties = FALSE)
      prev <- d |> filter(datetime <= latest$datetime[1] - hours(hrs)) |>
        slice_max(datetime, n = 1, with_ties = FALSE)
      if (nrow(prev) == 0) return(NA_real_)
      latest$value[1] - prev$value[1]
    }

    temp      <- get_latest("Air Temperature", port = 1)
    hum       <- get_latest("Relative Humidity", port = 1)
    solar     <- get_latest("Solar Radiation", port = 1)
    wind_spd  <- get_latest("Wind Speed", port = 1)
    gust_spd  <- get_latest("Gust Speed", port = 1)
    precip_3h <- get_recent_max("Precipitation", port = 1, hrs = 3)
    press_chg <- get_recent_delta("Atmospheric Pressure", port = 1, hrs = 3)
    strikes   <- get_recent_max("Strikes", port = 1, hrs = 1)
    vwc10     <- get_latest("Water Content", port = 2)
    vwc10_f   <- if (!is.na(vwc10) && vwc10 > 1.5) vwc10 / 100 else vwc10

    # Dew point (Magnus approximation) for Fog risk
    dew_pt <- if (!is.na(temp) && !is.na(hum) && hum > 0) {
      a <- 17.27; b <- 237.7
      alpha <- ((a * temp) / (b + temp)) + log(hum / 100)
      (b * alpha) / (a - alpha)
    } else NA_real_
    dp_spread <- if (!is.na(temp) && !is.na(dew_pt)) temp - dew_pt else NA_real_

    # Heat Effect / Feels-Like
    fl <- calc_feels_like(temp, hum)

    # UV Index (API or ATMOS 41 Solar fallback)
    loc_u <- active_loc()
    uv_dat <- fetch_uv_index_loc(loc_u$lat, loc_u$lon, loc_u$key)
    uv_val <- if (!is.null(uv_dat) && !is.null(uv_dat$current$uv_index)) {
      as.numeric(uv_dat$current$uv_index)
    } else if (!is.na(solar)) {
      round(solar / 95, 1)
    } else NA_real_

    make_alert <- function(title, icon_cls, lvl_cls, badge_txt, badge_cls, msg) {
      div(class = paste("alert-card", lvl_cls),
          div(class = "alert-head",
              div(class = "alert-name",
                  tags$span(class = "alert-icon-box", tags$i(class = paste("fa", icon_cls))),
                  tags$span(title)),
              span(class = "alert-badge", badge_txt)
          ),
          div(class = "alert-msg", msg)
      )
    }

    # 1. Heat Effect Alert
    heat_card <- if (!is.na(fl) && fl >= 40) {
      make_alert("Heat Effect", "fa-temperature-high", "lvl-high", "Danger", "act-poor",
                 sprintf("Feels like %.1f°C (Temp %.1f°C, RH %.0f%%). Avoid strenuous outdoor work.", fl, temp, hum))
    } else if (!is.na(fl) && fl >= 35) {
      make_alert("Heat Effect", "fa-temperature-high", "lvl-warn", "Caution", "act-mod",
                 sprintf("Feels like %.1f°C. Stay hydrated and take shade breaks.", fl))
    } else if (!is.na(fl)) {
      make_alert("Heat Effect", "fa-temperature-high", "lvl-ok", "Normal", "act-ideal",
                 sprintf("Feels like %.1f°C (ATMOS 41: %.1f°C, %.0f%% RH).", fl, temp, hum))
    } else {
      make_alert("Heat Effect", "fa-temperature-high", "lvl-info", "—", "act-good", "Awaiting Temp & RH readings.")
    }

    # 2. Rain Alert
    rain_card <- if (!is.na(precip_3h) && precip_3h >= 5.0) {
      make_alert("Rain Alert", "fa-cloud-showers-heavy", "lvl-high", "Heavy", "act-poor",
                 sprintf("Station recorded %.1f mm rain in last 3h. Expect wet/slick surfaces.", precip_3h))
    } else if (!is.na(precip_3h) && precip_3h > 0.1) {
      make_alert("Rain Alert", "fa-cloud-rain", "lvl-warn", "Active", "act-mod",
                 sprintf("Light rain detected on ATMOS 41 (%.1f mm in last 3h).", precip_3h))
    } else if (!is.na(press_chg) && press_chg <= -1.2 && !is.na(hum) && hum >= 82) {
      make_alert("Rain Alert", "fa-cloud-rain", "lvl-info", "Watch", "act-good",
                 sprintf("Pressure falling (%+.1f kPa/3h) with %.0f%% RH — showers possible.", press_chg, hum))
    } else {
      make_alert("Rain Alert", "fa-cloud-sun", "lvl-ok", "Clear", "act-ideal",
                 "No rainfall recorded at station in the last 3 hours.")
    }

    # 3. UV Alert
    uv_card <- if (!is.na(uv_val) && uv_val >= 8) {
      make_alert("UV Alert", "fa-sun", "lvl-high", "Very High", "act-poor",
                 sprintf("UV %.1f — Avoid midday sun (10 AM–4 PM); use SPF 30+, hat & shades.", uv_val))
    } else if (!is.na(uv_val) && uv_val >= 6) {
      make_alert("UV Alert", "fa-sun", "lvl-warn", "High", "act-mod",
                 sprintf("UV %.1f — Reduce direct sun exposure and wear SPF 30+.", uv_val))
    } else if (!is.na(uv_val) && uv_val >= 3) {
      make_alert("UV Alert", "fa-sun", "lvl-info", "Moderate", "act-good",
                 sprintf("UV %.1f — Sunglasses and shade recommended near midday.", uv_val))
    } else {
      make_alert("UV Alert", "fa-sun", "lvl-ok", "Low", "act-ideal",
                 sprintf("UV %.1f — Low UV radiation right now.", if (is.na(uv_val)) 0 else uv_val))
    }

    # 4. Fog / Dew-Point Alert
    fog_card <- if (!is.na(hum) && hum >= 95 && !is.na(dp_spread) && dp_spread <= 1.2 && (is.na(wind_spd) || wind_spd < 3)) {
      make_alert("Fog Alert", "fa-smog", "lvl-high", "Likely", "act-poor",
                 sprintf("RH %.0f%%, Dew Point %.1f°C (spread %.1f°C), calm wind — fog/low visibility likely.", hum, dew_pt, dp_spread))
    } else if (!is.na(hum) && hum >= 90 && !is.na(dp_spread) && dp_spread <= 2.2) {
      make_alert("Fog Alert", "fa-smog", "lvl-warn", "Watch", "act-mod",
                 sprintf("High moisture (RH %.0f%%, spread %.1f°C) — patchy mist or dew possible.", hum, dp_spread))
    } else {
      make_alert("Fog Alert", "fa-smog", "lvl-ok", "Clear", "act-ideal",
                 if (!is.na(dew_pt)) sprintf("Dew Point %.1f°C (spread %.1f°C) — good visibility.", dew_pt, dp_spread)
                 else "Normal visibility conditions.")
    }

    # 5. Wind / Gust Alert
    wind_card <- if (!is.na(gust_spd) && gust_spd >= 12) {
      make_alert("Wind Alert", "fa-wind", "lvl-high", "Strong", "act-poor",
                 sprintf("Strong gusts detected (%.1f m/s). Secure loose field equipment.", gust_spd))
    } else if (!is.na(gust_spd) && gust_spd >= 8) {
      make_alert("Wind Alert", "fa-wind", "lvl-warn", "Breezy", "act-mod",
                 sprintf("Moderate gusts (%.1f m/s) at ATMOS 41.", gust_spd))
    } else {
      make_alert("Wind Alert", "fa-wind", "lvl-ok", "Calm", "act-ideal",
                 if (!is.na(wind_spd)) sprintf("Gentle wind (%.1f m/s).", wind_spd) else "Calm wind conditions.")
    }

    # 6. Lightning & Soil Dryness Alert
    extra_card <- if (!is.na(strikes) && strikes > 0) {
      make_alert("Lightning Alert", "fa-bolt", "lvl-high", "Active", "act-poor",
                 sprintf("%.0f lightning strike(s) detected near station in the last hour!", strikes))
    } else if (!is.na(vwc10_f) && vwc10_f < 0.18) {
      make_alert("Soil Dryness", "fa-tint-slash", "lvl-warn", "Dry", "act-mod",
                 sprintf("TEROS 12 (10 cm) is dry at %.3f m³/m³. Consider irrigation.", vwc10_f))
    } else if (!is.na(vwc10_f) && vwc10_f >= 0.45) {
      make_alert("Soil Saturation", "fa-water", "lvl-info", "Wet", "act-good",
                 sprintf("TEROS 12 (10 cm) is saturated (%.3f m³/m³). Hold irrigation.", vwc10_f))
    } else {
      make_alert("Lightning & Soil", "fa-shield-alt", "lvl-ok", "All Clear", "act-ideal",
                 "No nearby lightning; root-zone soil moisture within normal range.")
    }

    div(class = "alerts-grid", heat_card, rain_card, uv_card, fog_card, wind_card, extra_card)
  })

  # ---- Activity & Field Forecast (100% Station Data: ATMOS 41 + TEROS 12) ----
  output$activity_forecast_ui <- renderUI({
    df <- safe_valid(readings_c())
    if (!has_data(df)) {
      return(div(class = "activity-card",
                 tags$p(class = "activity-desc", "Waiting for live ATMOS 41 & TEROS 12 station readings…")))
    }

    get_latest <- function(m, port = NULL) {
      d <- df |> filter(measurement == m)
      if (!is.null(port)) d <- d |> filter(port_num == port)
      d <- d |> slice_max(datetime, n = 1, with_ties = FALSE)
      if (nrow(d) == 0) NA_real_ else d$value[1]
    }

    get_recent_delta <- function(m, port = 1, hrs = 3) {
      d <- df |> filter(measurement == m)
      if (!is.null(port)) d <- d |> filter(port_num == port)
      if (nrow(d) < 2) return(NA_real_)
      latest <- d |> slice_max(datetime, n = 1, with_ties = FALSE)
      prev <- d |> filter(datetime <= latest$datetime[1] - hours(hrs)) |>
        slice_max(datetime, n = 1, with_ties = FALSE)
      if (nrow(prev) == 0) return(NA_real_)
      latest$value[1] - prev$value[1]
    }

    get_recent_max <- function(m, port = 1, hrs = 3) {
      d <- df |> filter(measurement == m)
      if (!is.null(port)) d <- d |> filter(port_num == port)
      if (nrow(d) == 0) return(NA_real_)
      latest_ts <- max(d$datetime, na.rm = TRUE)
      sub <- d |> filter(datetime >= latest_ts - hours(hrs))
      if (nrow(sub) == 0) NA_real_ else max(sub$value, na.rm = TRUE)
    }

    temp      <- get_latest("Air Temperature", port = 1)
    hum       <- get_latest("Relative Humidity", port = 1)
    solar     <- get_latest("Solar Radiation", port = 1)
    wind_spd  <- get_latest("Wind Speed", port = 1)
    gust_spd  <- get_latest("Gust Speed", port = 1)
    precip_3h <- get_recent_max("Precipitation", port = 1, hrs = 3)
    press_chg <- get_recent_delta("Atmospheric Pressure", port = 1, hrs = 3)
    vwc10     <- get_latest("Water Content", port = 2)
    vwc20     <- get_latest("Water Content", port = 3)
    vwc30     <- get_latest("Water Content", port = 4)

    # Normalize VWC to fraction (0–1 m³/m³) if reported in %
    to_frac <- function(x) if (!is.na(x) && x > 1.5) x / 100 else x
    vwc10_f <- to_frac(vwc10)
    vwc20_f <- to_frac(vwc20)
    vwc30_f <- to_frac(vwc30)

    # Derive local rain signal purely from ATMOS 41 telemetry
    recent_rain <- (!is.na(precip_3h) && precip_3h > 0.1)
    press_drop  <- (!is.na(press_chg) && press_chg <= -1.2)
    rain_risk   <- recent_rain || (press_drop && !is.na(hum) && hum >= 82)

    make_card <- function(title, icon_cls, icon_bg, icon_col, rating, badge_cls, desc) {
      accent_cls <- switch(badge_cls,
        "act-ideal" = "accent-ideal",
        "act-good"  = "accent-good",
        "act-mod"   = "accent-mod",
        "act-poor"  = "accent-poor",
        "accent-good"
      )
      div(class = paste("activity-card", accent_cls),
          div(class = "activity-top",
              div(class = "activity-icon-wrap", style = sprintf("background:%s; color:%s;", icon_bg, icon_col),
                  tags$i(class = paste("fa", icon_cls))),
              span(class = paste("activity-badge", badge_cls), rating)
          ),
          tags$h5(class = "activity-title", title),
          tags$p(class = "activity-desc", desc)
      )
    }

    # 1. Running & Walking (ATMOS 41 Temp, RH, Wind, Precip)
    if (recent_rain) {
      run_card <- make_card("Running & Walking", "fa-running", "rgba(239,68,68,0.16)", "#f87171", "Poor", "act-poor",
                            sprintf("Rain recorded on ATMOS 41 (%.1f mm in last 3h).", precip_3h))
    } else if (!is.na(temp) && temp <= 29 && (!is.na(hum) && hum <= 80) && (is.na(wind_spd) || wind_spd < 6)) {
      run_card <- make_card("Running & Walking", "fa-running", "rgba(34,197,94,0.16)", "#4ade80", "Ideal", "act-ideal",
                            sprintf("Station reads %.1f°C & %.0f%% RH — comfortable for outdoor exercise.", temp, hum))
    } else if (!is.na(temp) && temp >= 33) {
      run_card <- make_card("Running & Walking", "fa-running", "rgba(245,158,11,0.16)", "#fbbf24", "Caution", "act-mod",
                            sprintf("Hot at %.1f°C (ATMOS 41). Hydrate well or wait for cooler hours.", temp))
    } else {
      run_card <- make_card("Running & Walking", "fa-running", "rgba(14,165,233,0.16)", "#38bdf8", "Good", "act-good",
                            sprintf("Live station: %.1f°C, %.0f%% RH. Fair conditions outdoors.",
                                    if (is.na(temp)) 0 else temp, if (is.na(hum)) 0 else hum))
    }

    # 2. Field Irrigation (TEROS 12 10/20/30 cm + ATMOS 41 Rain/Pressure)
    if (recent_rain) {
      irr_card <- make_card("Field Irrigation", "fa-seedling", "rgba(14,165,233,0.16)", "#38bdf8", "Hold Off", "act-good",
                            sprintf("Station recorded %.1f mm rain recently. Pause watering.", precip_3h))
    } else if (rain_risk) {
      irr_card <- make_card("Field Irrigation", "fa-seedling", "rgba(14,165,233,0.16)", "#38bdf8", "Hold Off", "act-good",
                            sprintf("Falling pressure (%+.1f kPa) & high RH (%.0f%%) suggest showers.", press_chg, hum))
    } else if (!is.na(vwc10_f) && vwc10_f < 0.22) {
      irr_card <- make_card("Field Irrigation", "fa-seedling", "rgba(239,68,68,0.16)", "#f87171", "Recommended", "act-poor",
                            sprintf("10 cm soil is dry (%.3f m³/m³). Good time to irrigate.", vwc10_f))
    } else if (!is.na(vwc10_f) && vwc10_f >= 0.35) {
      irr_card <- make_card("Field Irrigation", "fa-seedling", "rgba(34,197,94,0.16)", "#4ade80", "Optimal", "act-ideal",
                            sprintf("Soil moisture is ample (10 cm: %.3f m³/m³). No irrigation needed.", vwc10_f))
    } else {
      sub_txt <- if (!is.na(vwc10_f)) sprintf("10 cm: %.3f m³/m³", vwc10_f) else "Checking TEROS 12 profile"
      if (!is.na(vwc20_f)) sub_txt <- paste0(sub_txt, sprintf(" | 20 cm: %.3f", vwc20_f))
      irr_card <- make_card("Field Irrigation", "fa-seedling", "rgba(245,158,11,0.16)", "#fbbf24", "Monitor", "act-mod",
                            paste0("Moderate root-zone moisture (", sub_txt, ")."))
    }

    # 3. Laundry & Drying (ATMOS 41 Solar Radiation, RH, Rain)
    if (recent_rain) {
      dry_card <- make_card("Laundry & Drying", "fa-sun", "rgba(239,68,68,0.16)", "#f87171", "Poor", "act-poor",
                            "Recent rainfall on ATMOS 41 — keep laundry or crops covered.")
    } else if (!is.na(solar) && solar >= 450 && (!is.na(hum) && hum < 75)) {
      dry_card <- make_card("Laundry & Drying", "fa-sun", "rgba(34,197,94,0.16)", "#4ade80", "Ideal", "act-ideal",
                            sprintf("Strong sun (%.0f W/m²) & %.0f%% RH for fast drying.", solar, hum))
    } else if (!is.na(solar) && solar >= 150) {
      dry_card <- make_card("Laundry & Drying", "fa-sun", "rgba(14,165,233,0.16)", "#38bdf8", "Good", "act-good",
                            sprintf("Moderate station solar irradiance (%.0f W/m²).", solar))
    } else {
      dry_card <- make_card("Laundry & Drying", "fa-sun", "rgba(245,158,11,0.16)", "#fbbf24", "Slow", "act-mod",
                            sprintf("Low sunlight (%.0f W/m²) — drying will be slow.", if (is.na(solar)) 0 else solar))
    }

    # 4. Commuting & Driving (ATMOS 41 Rain & Wind/Gusts)
    if (recent_rain || (!is.na(gust_spd) && gust_spd >= 10)) {
      drv_card <- make_card("Commuting", "fa-car", "rgba(245,158,11,0.16)", "#fbbf24", "Careful", "act-mod",
                            if (recent_rain) sprintf("Wet surfaces — %.1f mm rain recorded in last 3h.", precip_3h)
                            else sprintf("Gusty wind on station (%.1f m/s).", gust_spd))
    } else {
      drv_card <- make_card("Commuting", "fa-car", "rgba(34,197,94,0.16)", "#4ade80", "Clear", "act-ideal",
                            "No recent rain or strong gusts recorded at station.")
    }

    # 5. Sky & Photography (ATMOS 41 Solar Radiation & Humidity)
    if (!recent_rain && !is.na(hum) && hum < 80 && !is.na(solar) && solar >= 200) {
      sky_card <- make_card("Sky & Photography", "fa-camera", "rgba(139,92,246,0.16)", "#a78bfa", "Good", "act-good",
                            sprintf("Clear station visibility (%.0f W/m², %.0f%% RH).", solar, hum))
    } else if (recent_rain || rain_risk) {
      sky_card <- make_card("Sky & Photography", "fa-camera", "rgba(245,158,11,0.16)", "#fbbf24", "Mixed", "act-mod",
                            "Wet or overcast conditions detected by ATMOS 41.")
    } else {
      sky_card <- make_card("Sky & Photography", "fa-camera", "rgba(14,165,233,0.16)", "#38bdf8", "Fair", "act-good",
                            "Fair light & calm air at Ariviyal Nagar Station.")
    }

    div(class = "activity-grid", run_card, irr_card, dry_card, drv_card, sky_card)
  })

  # ---- Visual Soil Moisture Profile (TEROS 12: 10 cm, 20 cm, 30 cm) ----
  output$soil_profile_ui <- renderUI({
    df <- safe_valid(readings_c())
    if (!has_data(df)) return(NULL)
    vwc_df <- df |> filter(measurement == "Water Content", port_num %in% c(2, 3, 4))
    if (!has_data(vwc_df)) return(NULL)

    depths <- list(
      list(port = 2, label = "10 cm"),
      list(port = 3, label = "20 cm"),
      list(port = 4, label = "30 cm")
    )

    rows <- lapply(depths, function(d) {
      sub <- vwc_df |> filter(port_num == d$port) |> slice_max(datetime, n = 1, with_ties = FALSE)
      if (nrow(sub) == 0) return(NULL)
      val <- sub$value[1]
      unit <- sub$unit[1] %||% "%"
      # Normalize to fraction 0..1 for status classification
      frac <- if (val > 1.5) val / 100 else val
      pct <- min(max(frac * 100, 0), 100)
      if (is.na(frac)) {
        bar_bg <- "linear-gradient(90deg, #64748b, #94a3b8)"; st_lbl <- "—"; st_col <- "#94a3b8"
      } else if (frac < 0.20) {
        bar_bg <- "linear-gradient(90deg, #ea580c, #f59e0b)"; st_lbl <- "Dry"; st_col <- "#fbbf24"
      } else if (frac < 0.35) {
        bar_bg <- "linear-gradient(90deg, #0284c7, #38bdf8)"; st_lbl <- "Moderate"; st_col <- "#38bdf8"
      } else if (frac < 0.45) {
        bar_bg <- "linear-gradient(90deg, #16a34a, #4ade80)"; st_lbl <- "Optimal"; st_col <- "#4ade80"
      } else {
        bar_bg <- "linear-gradient(90deg, #7c3aed, #a78bfa)"; st_lbl <- "Wet"; st_col <- "#a78bfa"
      }
      div(class = "soil-layer-row",
          div(class = "soil-depth-badge", d$label),
          div(class = "soil-bar-track",
              div(class = "soil-bar-fill", style = sprintf("width:%.1f%%; background:%s;", pct, bar_bg))),
          div(class = "soil-val-wrap",
              div(class = "soil-val-label", sprintf("%.3f %s", val, unit)),
              div(class = "soil-status-tag", style = sprintf("color:%s;", st_col), st_lbl))
      )
    })

    rows <- Filter(Negate(is.null), rows)
    if (length(rows) == 0) return(NULL)
    div(class = "soil-profile-card",
        div(style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:8px; margin-bottom:12px;",
            tags$span(style = "font-size:12px; color:#94a3b8; font-weight:600;",
                      tags$i(class = "fa fa-water", style = "color:#38bdf8; margin-right:6px;"),
                      "Root-Zone Volumetric Water Content (Ports 2–4)"),
            div(style = "display:flex; gap:10px; font-size:10.5px; color:#94a3b8;",
                tags$span(tags$span(style="color:#fbbf24;", "●"), " Dry (<0.20)"),
                tags$span(tags$span(style="color:#38bdf8;", "●"), " Mod"),
                tags$span(tags$span(style="color:#4ade80;", "●"), " Optimal"),
                tags$span(tags$span(style="color:#a78bfa;", "●"), " Wet (≥0.45)")
            )
        ),
        rows
    )
  })

  # ---- Short-Term Return Level Summary Card on Home (Today Tab) ----
  output$home_return_summary_ui <- renderUI({
    df <- safe_valid(readings_c())
    if (!has_data(df)) return(NULL)
    t_df <- df |> filter(measurement == "Air Temperature", port_num == 1)
    if (!has_data(t_df)) {
      t_df <- df |> filter(measurement == "Air Temperature")
    }
    if (!has_data(t_df)) return(NULL)

    block_max <- t_df |>
      mutate(blk = floor_date(datetime, unit = "hour")) |>
      group_by(blk) |>
      summarise(max_val = max(value, na.rm = TRUE), .groups = "drop") |>
      filter(is.finite(max_val))
    n <- nrow(block_max)
    if (n < 6) {
      return(div(class = "soil-profile-card", style = "margin-bottom:12px;",
                 tags$span(style = "color:#94a3b8; font-size:13px;",
                           "Short-term return levels will appear once at least 6 hours of ATMOS 41 Air Temperature data are loaded.")))
    }

    s <- sd(block_max$max_val, na.rm = TRUE)
    m <- mean(block_max$max_val, na.rm = TRUE)
    if (!is.finite(s) || s == 0) return(NULL)
    beta <- s * sqrt(6) / pi
    mu   <- m - 0.57721566 * beta

    calc_rl <- function(rp) mu - beta * log(-log(1 - 1 / rp))
    obs_max_row <- block_max |> slice_max(max_val, n = 1, with_ties = FALSE)
    obs_max     <- obs_max_row$max_val[1]
    obs_max_ts  <- format(obs_max_row$blk[1], "%b %d, %H:00")
    cur_t       <- t_df |> slice_max(datetime, n = 1, with_ties = FALSE) |> pull(value)
    cur_t       <- if (length(cur_t) > 0) cur_t[1] else NA_real_

    # Empirical return period of the current temperature (hours)
    p_cur <- if (!is.na(cur_t)) 1 - exp(-exp(-(cur_t - mu) / beta)) else NA_real_
    rp_cur_txt <- if (!is.na(p_cur) && p_cur > 0 && p_cur < 1) {
      rp_val <- 1 / p_cur
      if (rp_val >= 48) sprintf("Every ~%.1f d", rp_val / 24) else sprintf("Every ~%.0f h", max(rp_val, 1))
    } else "—"

    # Prob. of exceeding 35°C in next 24 hours
    p_hr_35 <- 1 - exp(-exp(-(35 - mu) / beta))
    p_24_35 <- (1 - (1 - p_hr_35)^24) * 100
    p_24_35 <- min(max(p_24_35, 0), 100)

    unit <- t_df$unit[1] %||% "°C"

    cards <- list(
      list(lbl = "12-Hour Return", val = sprintf("%.1f", calc_rl(12)), unit = unit,
           tag = "Twice Daily", col = "#38bdf8",
           sub = if (!is.na(cur_t)) sprintf("%+.1f%s vs current", calc_rl(12) - cur_t, unit) else "Short-term peak"),
      list(lbl = "24-Hour (1d) Return", val = sprintf("%.1f", calc_rl(24)), unit = unit,
           tag = "Daily Peak", col = "#f59e0b",
           sub = if (!is.na(cur_t)) sprintf("%+.1f%s vs current", calc_rl(24) - cur_t, unit) else "Expected 1-day max"),
      list(lbl = "72-Hour (3d) Return", val = sprintf("%.1f", calc_rl(72)), unit = unit,
           tag = "3-Day Extreme", col = "#f97316",
           sub = "Design / stress reference"),
      list(lbl = "Observed Max", val = sprintf("%.1f", obs_max), unit = unit,
           tag = obs_max_ts, col = "#ef4444",
           sub = sprintf("Now: %.1f%s • %s", if (is.na(cur_t)) 0 else cur_t, unit, rp_cur_txt)),
      list(lbl = "Exceedance ≥ 35°C", val = sprintf("%.0f", p_24_35), unit = "%",
           tag = "Next 24h", col = if (p_24_35 >= 50) "#ef4444" else if (p_24_35 >= 20) "#f59e0b" else "#22c55e",
           sub = "24h heat-threshold risk")
    )

    card_els <- lapply(cards, function(c) {
      div(class = "return-card", style = sprintf("--rc-accent:%s;", c$col),
          div(class = "return-top",
              span(class = "return-lbl", c$lbl),
              span(class = "return-tag", c$tag)),
          div(class = "return-val",
              span(c$val),
              span(class = "return-unit", c$unit)),
          div(class = "return-sub", c$sub))
    })

    div(
      div(class = "return-grid", card_els),
      div(class = "return-meta-bar",
          tags$span(sprintf("Gumbel fit from %d hourly blocks (μ = %.1f%s, β = %.2f)", n, mu, unit, beta)),
          tags$a(href = "#", onclick = "switchMobileTab('analytics'); return false;",
                 style = "color:#38bdf8; font-weight:600; text-decoration:none;",
                 "View Full Return Curve →"))
    )
  })

  # ---- All Latest Sensor Values Grid on Home ----
  output$all_latest_cards <- renderUI({
    df <- safe_valid(readings_c())
    if (!has_data(df)) return(NULL)
    
    priority <- c("Air Temperature", "Relative Humidity", "Water Content",
                  "Solar Radiation", "Vapor Pressure", "Electrical Conductivity", "Battery Voltage")
    all_m <- unique(df$measurement)
    ordered_m <- c(intersect(priority, all_m), sort(setdiff(all_m, priority)))
    
    cards <- unlist(lapply(ordered_m, function(m) {
      dm <- df |> filter(measurement == m)
      ports <- sort(unique(dm$port_num))
      lapply(ports, function(p_num) {
        d <- dm |> filter(port_num == p_num)
        latest <- d |> slice_max(datetime, n = 1, with_ties = FALSE)
        val <- latest$value[1]
        unit <- latest$unit[1] %||% ""
        prev <- d |> filter(datetime <= latest$datetime[1] - hours(1)) |>
          slice_max(datetime, n = 1, with_ties = FALSE)
        delta_txt <- if (nrow(prev) > 0) {
          sprintf("%+.2f %s vs 1h ago", val - prev$value[1], unit)
        } else {
          format(latest$datetime[1], "%H:%M")
        }
        depth_lbl <- if (length(ports) > 1) paste0(" — ", port_label(p_num)) else ""
        
        column(
          width = 6, sm = 4, md = 3,
          style = "margin-bottom: 12px;",
          div(class = "metric-card",
              style = paste0("border-left-color:", sensor_color(m)),
              div(class = "metric-label", paste0(m, depth_lbl)),
              div(class = "metric-number",
                  span(format(round(val, 2), nsmall = 1)),
                  span(class = "metric-unit", unit)),
              div(style = "font-size:11px;color:var(--text-muted);margin-top:6px;", delta_txt)
          )
        )
      })
    }), recursive = FALSE)
    
    fluidRow(cards)
  })
  
  # ---- Forecast Verification & Station-Calibrated Trajectory Plot (Charts Tab) ----
  output$plot_forecast_verify <- renderPlotly({
    fc <- forecast_val()
    df <- safe_valid(readings_c())
    if (is.null(fc) || is.null(fc$hourly)) return(plotly_empty())
    
    om_df <- tibble(
      datetime = ymd_hm(fc$hourly$time, tz = TZ_DISPLAY),
      cal_temp = fc$hourly$temperature_2m,
      raw_temp = fc$hourly$temperature_2m_raw %||% fc$hourly$temperature_2m
    )
    
    p <- plot_ly(om_df, x = ~datetime) |>
      add_lines(y = ~raw_temp, name = "Raw Global NWP (Open-Meteo)",
                line = list(color = "#94a3b8", width = 1.8, dash = "dot")) |>
      add_lines(y = ~cal_temp, name = "ATMOS 41 Calibrated Forecast",
                line = list(color = "#22c55e", width = 2.8, shape = "spline", smoothing = 0.7))
    
    if (has_data(df)) {
      obs_df <- df |>
        filter(measurement == "Air Temperature", port_num == 1) |>
        arrange(datetime)
      if (has_data(obs_df)) {
        p <- p |>
          add_lines(data = obs_df, x = ~datetime, y = ~value,
                    name = "ATMOS 41 Gen 2 Observed",
                    line = list(color = "#0ea5e9", width = 2.6))
      }
    }
    
    title_txt <- if (isTRUE(fc$is_calibrated)) {
      sprintf("Station-Calibrated Temperature Forecast (RMSE: %.2f°C, Mean Bias: %+.2f°C)",
              fc$calibration_rmse, fc$calibration_bias)
    } else {
      "Short-Term Temperature Forecast (Open-Meteo NWP)"
    }
    
    p |>
      plot_theme() |>
      layout(
        title = list(text = title_txt, font = list(size = 13, color = "#94a3b8"), x = 0.01),
        xaxis = list(title = ""),
        yaxis = list(title = "Air Temperature (°C)", rangemode = "normal")
      )
  })
  
  # ---- Primary plot (Charts Tab) ----
  output$plot_primary <- renderPlotly({
    df <- readings_c()
    if (!has_data(df)) return(plotly_empty())
    d <- safe_valid(df) |> filter(measurement == "Air Temperature", port_num == 1) |> arrange(datetime)
    if (!has_data(d)) {
      first_meas <- safe_valid(df) |> pull(measurement) |> unique() |> first()
      d <- safe_valid(df) |> filter(measurement == first_meas) |> arrange(datetime)
    }
    if (!has_data(d)) return(plotly_empty())
    
    col_hex  <- sensor_color(d$measurement[1])
    unit_lbl <- d$unit[1] %||% ""
    max_pt   <- d |> slice_max(value, n = 1, with_ties = FALSE)
    min_pt   <- d |> slice_min(value, n = 1, with_ties = FALSE)
    
    plot_ly(d, x = ~datetime, y = ~value, type = "scatter", mode = "lines",
            name = d$measurement[1],
            line = list(color = col_hex, width = 3, shape = "spline", smoothing = 0.8),
            fill = "tozeroy",
            fillcolor = hex_to_rgba(col_hex, 0.22),
            hovertemplate = paste0("<b>%{y:.2f} ", unit_lbl, "</b><br>%{x|%b %d, %H:%M}<extra></extra>")) |>
      add_markers(
        data = bind_rows(max_pt, min_pt),
        x = ~datetime, y = ~value,
        marker = list(size = 8, color = "#f8fafc", line = list(color = col_hex, width = 2.5)),
        showlegend = FALSE,
        hoverinfo = "skip"
      ) |>
      plot_theme() |>
      layout(
        title = list(text = paste0(d$measurement[1], " — Colombo Time"),
                     font = list(size = 14, color = "#94a3b8"), x = 0.01),
        xaxis = list(
          title = "",
          rangeselector = list(
            bgcolor = "#1e293b", activecolor = col_hex, bordercolor = "#334155",
            font = list(color = "#e2e8f0", size = 11),
            buttons = list(
              list(count = 6,  label = "6h",  step = "hour", stepmode = "backward"),
              list(count = 24, label = "24h", step = "hour", stepmode = "backward"),
              list(step = "all", label = "All")
            )
          )
        ),
        yaxis = list(title = unit_lbl, rangemode = "normal"),
        annotations = list(
          list(x = max_pt$datetime[1], y = max_pt$value[1],
               text = sprintf("Peak: %.1f%s", max_pt$value[1], unit_lbl),
               showarrow = TRUE, arrowhead = 0, ax = 0, ay = -24,
               font = list(size = 11, color = "#f8fafc"),
               bgcolor = hex_to_rgba(col_hex, 0.85), borderpad = 4),
          list(x = min_pt$datetime[1], y = min_pt$value[1],
               text = sprintf("Low: %.1f%s", min_pt$value[1], unit_lbl),
               showarrow = TRUE, arrowhead = 0, ax = 0, ay = 24,
               font = list(size = 11, color = "#cbd5e1"),
               bgcolor = "#1e293b", bordercolor = "#334155", borderpad = 4)
        )
      )
  })
  
  # ---- Small multiples (Charts Tab) ----
  output$multi_plots <- renderUI({
    df <- safe_valid(readings_c())
    if (!has_data(df)) {
      return(div(class = "empty-state",
                 div(class = "empty-icon", tags$i(class = "fa fa-chart-line")),
                 h4("No data yet"),
                 p("Waiting for readings from the ZENTRA station…")))
    }
    measurements <- sort(unique(df$measurement))
    n <- length(measurements)
    col_width <- if (n == 1) 12 else 6
    fluidRow(
      lapply(seq_along(measurements), function(i) {
        m <- measurements[i]
        column(col_width,
               div(class = "small-multiple-card",
                   div(class = "small-multiple-title",
                       tags$span(class = "sm-dot", style = paste0("background:", sensor_color(m))),
                       tags$span(m)),
                   plotlyOutput(paste0("plot_meas_", i), height = 210)
               ))
      })
    )
  })
  
  observe({
    df <- safe_valid(readings_c())
    if (!has_data(df)) return()
    measurements <- sort(unique(df$measurement))
    for (i in seq_along(measurements)) {
      local({
        idx <- i
        m <- measurements[idx]
        output[[paste0("plot_meas_", idx)]] <- renderPlotly({
          d <- safe_valid(readings_c()) |>
            filter(measurement == m) |>
            arrange(datetime)
          if (!has_data(d)) return(plotly_empty())
          if (n_distinct(d$port_num) > 1) {
            d <- d |> mutate(port_desc = port_label(port_num))
            plot_ly(d, x = ~datetime, y = ~value, color = ~port_desc,
                    type = "scatter", mode = "lines",
                    line = list(width = 2, shape = "spline", smoothing = 0.7),
                    hovertemplate = "%{x|%b %d, %H:%M}<br><b>%{y:.2f}</b><extra>%{fullData.name}</extra>") |>
              plot_theme() |>
              layout(showlegend = TRUE,
                     legend = list(orientation = "h", y = -0.28, font = list(size = 9)),
                     margin = list(l = 45, r = 15, t = 10, b = 35),
                     yaxis = list(title = d$unit[1] %||% "", rangemode = "normal"),
                     xaxis = list(title = ""))
          } else {
            c_hex <- sensor_color(m)
            plot_ly(d, x = ~datetime, y = ~value, type = "scatter", mode = "lines",
                    line = list(color = c_hex, width = 2.2, shape = "spline", smoothing = 0.7),
                    fill = "tozeroy",
                    fillcolor = hex_to_rgba(c_hex, 0.14),
                    hovertemplate = "%{x|%b %d, %H:%M}<br><b>%{y:.2f}</b> %{text}<extra></extra>",
                    text = ~unit) |>
              plot_theme() |>
              layout(showlegend = FALSE,
                     margin = list(l = 45, r = 15, t = 10, b = 30),
                     yaxis = list(title = d$unit[1] %||% "", rangemode = "normal"),
                     xaxis = list(title = ""))
          }
        })
      })
    }
  })
  
  # ---- Analytics Tab Sensor Selector ----
  output$analytics_sensor_selector <- renderUI({
    df <- safe_valid(readings_c())
    if (!has_data(df)) return(div("No sensors available"))
    measurements <- unique(df$measurement)
    default_m <- if ("Air Temperature" %in% measurements) "Air Temperature" else measurements[1]
    selectInput("analytics_meas", NULL, choices = measurements, selected = default_m)
  })
  
  analytics_target <- reactive({
    df <- safe_valid(readings_c())
    if (!has_data(df)) return(NULL)
    if (!is.null(input$analytics_meas) && input$analytics_meas %in% df$measurement) {
      input$analytics_meas
    } else if ("Air Temperature" %in% df$measurement) {
      "Air Temperature"
    } else {
      df$measurement[1]
    }
  })

  output$analytics_port_selector <- renderUI({
    df <- safe_valid(readings_c())
    target <- analytics_target()
    if (!has_data(df) || is.null(target)) return(NULL)
    ports <- sort(unique(df$port_num[df$measurement == target]))
    if (length(ports) <= 1) return(NULL)
    choices <- setNames(ports, port_label(ports))
    selectInput("analytics_port", "Depth / Port", choices = choices, selected = ports[1])
  })

  analytics_data <- reactive({
    df <- safe_valid(readings_c())
    target <- analytics_target()
    if (!has_data(df) || is.null(target)) return(tibble())
    dd <- df |> filter(measurement == target)
    ports <- sort(unique(dd$port_num))
    if (length(ports) > 1 && !is.null(input$analytics_port)) {
      sel_p <- as.integer(input$analytics_port)
      if (sel_p %in% ports) dd <- dd |> filter(port_num == sel_p)
    }
    dd
  })
  
  # ---- Diurnal profile ----
  output$plot_diurnal <- renderPlotly({
    df <- safe_valid(readings_c())
    target <- analytics_target()
    if (!has_data(df) || is.null(target)) return(plotly_empty())
    c_hex <- sensor_color(target)
    
    dd <- analytics_data() |>
      mutate(hour = hour(datetime)) |>
      group_by(hour) |>
      summarise(
        avg = mean(value, na.rm = TRUE),
        lo  = min(value, na.rm = TRUE),
        hi  = max(value, na.rm = TRUE),
        .groups = "drop"
      )
    
    plot_ly(dd, x = ~hour) |>
      add_ribbons(ymin = ~lo, ymax = ~hi, name = "Hourly Range",
                  fillcolor = hex_to_rgba(c_hex, 0.16),
                  line = list(color = "transparent")) |>
      add_trace(y = ~avg, type = "scatter", mode = "lines+markers",
                name = "Hourly Mean",
                line = list(color = c_hex, width = 3, shape = "spline"),
                marker = list(size = 6, color = "#f8fafc", line = list(color = c_hex, width = 2))) |>
      plot_theme() |>
      layout(title = list(text = paste(target, "— Hourly Profile"),
                          font = list(size = 14, color = "#94a3b8"), x = 0.01),
             xaxis = list(title = "Hour of Day (Colombo)", dtick = 2),
             yaxis = list(title = target))
  })
  
  # ---- Daily min/mean/max ----
  output$plot_daily_range <- renderPlotly({
    df <- safe_valid(readings_c())
    target <- analytics_target()
    if (!has_data(df) || is.null(target)) return(plotly_empty())
    c_hex <- sensor_color(target)
    
    dd <- analytics_data() |>
      mutate(day = as.Date(datetime)) |>
      group_by(day) |>
      summarise(min = min(value, na.rm = TRUE),
                mean = mean(value, na.rm = TRUE),
                max = max(value, na.rm = TRUE), .groups = "drop")
    
    plot_ly(dd, x = ~day) |>
      add_ribbons(ymin = ~min, ymax = ~max,
                  name = "Min–Max Range",
                  fillcolor = hex_to_rgba(c_hex, 0.22),
                  line = list(color = "transparent")) |>
      add_trace(y = ~mean, type = "scatter", mode = "lines+markers",
                name = "Daily Mean",
                line = list(color = c_hex, width = 3, shape = "spline"),
                marker = list(size = 7, color = "#f8fafc", line = list(color = c_hex, width = 2))) |>
      plot_theme() |>
      layout(title = list(text = paste(target, "— Daily Range"),
                          font = list(size = 14, color = "#94a3b8"), x = 0.01),
             xaxis = list(title = ""),
             yaxis = list(title = target))
  })
  
  # ---- Heatmap ----
  output$plot_heatmap <- renderPlotly({
    df <- safe_valid(readings_c())
    target <- analytics_target()
    if (!has_data(df) || is.null(target)) return(plotly_empty())
    
    dd <- analytics_data() |>
      mutate(day = as.character(as.Date(datetime)), hour = hour(datetime)) |>
      group_by(day, hour) |>
      summarise(avg = mean(value, na.rm = TRUE), .groups = "drop")
    if (!has_data(dd)) return(plotly_empty())
    
    plot_ly(dd, x = ~hour, y = ~day, z = ~avg, type = "heatmap",
            colorscale = "YlOrRd",
            xgap = 2, ygap = 2,
            colorbar = list(title = list(text = target, font = list(size = 11)), thickness = 12),
            hovertemplate = "Date: %{y}<br>Hour: %{x}:00<br><b>%{z:.1f}</b><extra></extra>") |>
      plot_theme() |>
      layout(title = list(text = paste(target, "Heatmap (Colombo Time)"),
                          font = list(size = 14, color = "#94a3b8"), x = 0.01),
             xaxis = list(title = "Hour of Day", dtick = 2, showgrid = FALSE),
             yaxis = list(title = "", showgrid = FALSE))
  })
  
  # ---- Histogram ----
  output$plot_hist <- renderPlotly({
    df <- safe_valid(readings_c())
    target <- analytics_target()
    if (!has_data(df) || is.null(target)) return(plotly_empty())
    c_hex <- sensor_color(target)
    
    dd <- analytics_data()
    if (!has_data(dd)) return(plotly_empty())
    
    plot_ly(dd, x = ~value, type = "histogram",
            marker = list(color = hex_to_rgba(c_hex, 0.75),
                          line = list(color = c_hex, width = 1.2)),
            nbinsx = 35) |>
      plot_theme() |>
      layout(title = list(text = paste(target, "Distribution"),
                          font = list(size = 14, color = "#94a3b8"), x = 0.01),
             xaxis = list(title = dd$unit[1] %||% "Value"),
             yaxis = list(title = "Frequency"),
             bargap = 0.08)
  })
  
  # ---- Scatter: Temp vs Humidity ----
  output$plot_scatter <- renderPlotly({
    df <- safe_valid(readings_c())
    if (!has_data(df)) return(plotly_empty())
    if (!all(c("Air Temperature", "Relative Humidity") %in% df$measurement)) {
      return(plotly_empty() |> layout(
        annotations = list(text = "Need Air Temperature + Relative Humidity",
                           showarrow = FALSE)))
    }
    t_df <- df |> filter(measurement == "Air Temperature") |>
      select(datetime, temp = value)
    h_df <- df |> filter(measurement == "Relative Humidity") |>
      select(datetime, hum = value)
    joined <- inner_join(t_df, h_df, by = "datetime") |>
      mutate(hour_of_day = hour(datetime))
    if (!has_data(joined)) return(plotly_empty())
    
    plot_ly(joined, x = ~temp, y = ~hum, type = "scatter", mode = "markers",
            marker = list(
              color = ~hour_of_day,
              colorscale = "Plasma",
              size = 7,
              opacity = 0.8,
              colorbar = list(title = list(text = "Hour", font = list(size = 11)), thickness = 10),
              line = list(color = "#0f172a", width = 0.8)
            ),
            hovertemplate = "Temp: %{x:.1f}°C<br>Humidity: %{y:.1f}%<br>Hour: %{marker.color}:00<extra></extra>") |>
      plot_theme() |>
      layout(title = list(text = "Temperature vs Humidity (by Time of Day)",
                          font = list(size = 14, color = "#94a3b8"), x = 0.01),
             xaxis = list(title = "Air Temperature (°C)"),
             yaxis = list(title = "Relative Humidity (%)"))
  })
  
  # ---- Short-Term Return Level & Return Period (Gumbel Fit + Empirical Weibull) ----
  return_level_stats <- reactive({
    df <- analytics_data()
    if (!has_data(df)) return(NULL)
    # Use hourly maxima as short-term block maxima
    block_max <- df |>
      mutate(blk = floor_date(datetime, unit = "hour")) |>
      group_by(blk) |>
      summarise(max_val = max(value, na.rm = TRUE), .groups = "drop") |>
      filter(is.finite(max_val)) |>
      arrange(max_val)
    n <- nrow(block_max)
    if (n < 6) return(NULL)

    # Empirical Weibull plotting position: T = (n + 1) / (n + 1 - rank) in hours
    block_max <- block_max |>
      mutate(
        rank = row_number(),
        p_exceed = (n + 1 - rank) / (n + 1),
        return_period_hr = 1 / p_exceed
      )

    # Method-of-moments Gumbel fit: beta = s * sqrt(6) / pi, mu = mean - 0.57721566 * beta
    s <- sd(block_max$max_val, na.rm = TRUE)
    m <- mean(block_max$max_val, na.rm = TRUE)
    if (!is.finite(s) || s == 0) return(NULL)
    beta <- s * sqrt(6) / pi
    mu   <- m - 0.57721566 * beta

    # Standard short-term return periods in hours
    rp_grid <- c(2, 6, 12, 24, 48, 72, 168)
    rl_grid <- mu - beta * log(-log(1 - 1 / rp_grid))

    list(
      empirical = block_max,
      mu = mu,
      beta = beta,
      unit = df$unit[1] %||% "",
      target = analytics_target(),
      summary = tibble(
        period_hr = rp_grid,
        period_lbl = c("2 h", "6 h", "12 h", "24 h (1d)", "48 h (2d)", "72 h (3d)", "168 h (7d)"),
        return_level = round(rl_grid, 2)
      )
    )
  })

  output$plot_return_level <- renderPlotly({
    st <- return_level_stats()
    if (is.null(st)) {
      return(plotly_empty() |> layout(
        annotations = list(text = "Need at least 6 hours of data for return-level estimation",
                           showarrow = FALSE, font = list(color = "#94a3b8"))
      ))
    }
    c_hex <- sensor_color(st$target)
    t_seq <- exp(seq(log(1.1), log(max(168, max(st$empirical$return_period_hr, na.rm = TRUE))), length.out = 100))
    y_fit <- st$mu - st$beta * log(-log(1 - 1 / t_seq))

    plot_ly() |>
      add_trace(
        x = t_seq, y = y_fit,
        type = "scatter", mode = "lines",
        name = "Gumbel Return Curve",
        line = list(color = c_hex, width = 2.6, shape = "spline"),
        hovertemplate = "Return Period: %{x:.1f} h<br><b>Return Level: %{y:.2f}</b><extra>Gumbel Fit</extra>"
      ) |>
      add_trace(
        data = st$empirical, x = ~return_period_hr, y = ~max_val,
        type = "scatter", mode = "markers",
        name = "Observed Hourly Maxima",
        marker = list(size = 7, color = "#f8fafc", line = list(color = c_hex, width = 1.8)),
        hovertemplate = "Emp. Return Period: %{x:.1f} h<br><b>Max: %{y:.2f}</b><extra>Observed</extra>"
      ) |>
      plot_theme() |>
      layout(
        title = list(text = paste(st$target, "— Short-Term Return Level Plot"),
                     font = list(size = 13, color = "#94a3b8"), x = 0.01),
        xaxis = list(title = "Return Period (hours, log scale)", type = "log"),
        yaxis = list(title = paste0(st$target, if (nzchar(st$unit)) paste0(" (", st$unit, ")") else ""))
      )
  })

  output$return_level_table_ui <- renderUI({
    st <- return_level_stats()
    if (is.null(st)) {
      return(div(style = "color:#94a3b8; font-size:13px; padding:12px;",
                 "Waiting for sufficient hourly maxima to compute return levels."))
    }
    rows <- lapply(seq_len(nrow(st$summary)), function(i) {
      r <- st$summary[i, ]
      tags$tr(
        tags$td(style = "padding:6px 8px; border-bottom:1px solid rgba(148,163,184,0.14); color:#cbd5e1;", r$period_lbl),
        tags$td(style = "padding:6px 8px; border-bottom:1px solid rgba(148,163,184,0.14); text-align:right; font-weight:700; color:#f8fafc;",
                sprintf("%.2f %s", r$return_level, st$unit))
      )
    })
    div(
      style = "background:rgba(15,23,42,0.55); border:1px solid rgba(148,163,184,0.16); border-radius:12px; padding:12px;",
      tags$div(style = "font-size:12px; font-weight:700; color:#7dd3fc; margin-bottom:8px; letter-spacing:0.04em;",
               "ESTIMATED RETURN LEVELS"),
      tags$table(
        style = "width:100%; font-size:12.5px; border-collapse:collapse;",
        tags$thead(
          tags$tr(
            tags$th(style = "padding:6px 8px; border-bottom:1px solid rgba(148,163,184,0.28); color:#94a3b8; text-align:left;", "Return Period"),
            tags$th(style = "padding:6px 8px; border-bottom:1px solid rgba(148,163,184,0.28); color:#94a3b8; text-align:right;", "Return Level")
          )
        ),
        tags$tbody(rows)
      ),
      tags$div(style = "font-size:11px; color:#64748b; margin-top:8px;",
               sprintf("Gumbel fit: μ = %.2f, β = %.2f (%d hourly blocks)", st$mu, st$beta, nrow(st$empirical)))
    )
  })

  # ---- Gauges (Explicit Domain Grid for Crisp Display) ----
  output$plot_gauges <- renderPlotly({
    df <- readings_c()
    if (!has_data(df)) return(plotly_empty())
    df <- safe_valid(df)
    if (!has_data(df)) return(plotly_empty())
    latest <- function(m, port = NULL) {
      d <- df |> filter(measurement == m)
      if (!is.null(port)) d <- d |> filter(port_num == port)
      d <- d |> slice_max(datetime, n = 1, with_ties = FALSE)
      if (!has_data(d)) NA_real_ else d$value[1]
    }
    temp <- latest("Air Temperature", port = 1)
    hum  <- latest("Relative Humidity", port = 1)
    vwc  <- latest("Water Content", port = 2)
    vwc_unit <- {
      d <- df |> filter(measurement == "Water Content", port_num == 2) |> slice_max(datetime, n = 1, with_ties = FALSE)
      if (has_data(d)) d$unit[1] %||% "" else ""
    }
    # Normalize VWC to percentage if reported as fraction (0..1)
    if (!is.na(vwc) && vwc <= 1.0 && grepl("m3", vwc_unit, ignore.case = TRUE)) {
      vwc_disp <- round(vwc * 100, 1)
      vwc_title <- "Soil VWC 10 cm (%)"
    } else {
      vwc_disp <- round(vwc, 1)
      vwc_title <- "Soil VWC 10 cm (%)"
    }

    p <- plot_ly()
    specs <- list()
    if (!is.na(temp)) specs[[length(specs) + 1]] <- list(
      val = round(temp, 1), max = 45, title = "Air Temp (°C)", suffix = "°C", color = "#f97316",
      steps = list(
        list(range = list(0, 22),  color = "rgba(14, 165, 233, 0.25)"),
        list(range = list(22, 32), color = "rgba(34, 197, 94, 0.25)"),
        list(range = list(32, 45), color = "rgba(239, 68, 68, 0.30)")
      )
    )
    if (!is.na(hum)) specs[[length(specs) + 1]] <- list(
      val = round(hum, 1), max = 100, title = "Humidity (%)", suffix = "%", color = "#06b6d4",
      steps = list(
        list(range = list(0, 40),   color = "rgba(245, 158, 11, 0.25)"),
        list(range = list(40, 75),  color = "rgba(6, 182, 212, 0.25)"),
        list(range = list(75, 100), color = "rgba(59, 130, 246, 0.30)")
      )
    )
    if (!is.na(vwc_disp)) specs[[length(specs) + 1]] <- list(
      val = vwc_disp, max = 100, title = vwc_title, suffix = "%", color = "#8b5cf6",
      steps = list(
        list(range = list(0, 20),   color = "rgba(239, 68, 68, 0.25)"),
        list(range = list(20, 60),  color = "rgba(139, 92, 246, 0.28)"),
        list(range = list(60, 100), color = "rgba(14, 165, 233, 0.30)")
      )
    )

    k <- length(specs)
    if (k == 0) return(plotly_empty())

    gap <- 0.05
    w <- (1 - gap * (k - 1)) / k

    for (i in seq_along(specs)) {
      sp <- specs[[i]]
      x0 <- (i - 1) * (w + gap)
      x1 <- x0 + w
      p <- p |> add_trace(
        type = "indicator",
        mode = "gauge+number",
        value = sp$val,
        domain = list(x = c(x0, x1), y = c(0.05, 0.90)),
        number = list(
          suffix = sp$suffix,
          font = list(color = "#f8fafc", size = 28, family = "Inter, sans-serif")
        ),
        title = list(
          text = sp$title,
          font = list(color = "#cbd5e1", size = 14, family = "Inter, sans-serif")
        ),
        gauge = list(
          axis = list(
            range = list(0, sp$max),
            tickwidth = 1,
            tickcolor = "#94a3b8",
            tickfont = list(color = "#94a3b8", size = 11)
          ),
          bar = list(color = sp$color, thickness = 0.32),
          bgcolor = "rgba(30, 41, 59, 0.7)",
          borderwidth = 1,
          bordercolor = "rgba(148, 163, 184, 0.25)",
          steps = sp$steps,
          threshold = list(
            line = list(color = "#f8fafc", width = 3),
            thickness = 0.85,
            value = sp$val
          )
        )
      )
    }

    p |> layout(
      paper_bgcolor = "rgba(0,0,0,0)",
      plot_bgcolor  = "rgba(0,0,0,0)",
      margin = list(l = 20, r = 20, t = 35, b = 15),
      font = list(color = "#e2e8f0")
    ) |> config(displayModeBar = FALSE)
  })
  
  # ---- Sensor selector (Charts Tab) ----
  output$sensor_selector <- renderUI({
    df <- safe_valid(readings_c())
    if (!has_data(df)) return(div("No valid sensors detected"))
    measurements <- unique(df$measurement)
    if (length(measurements) == 0) return(div("No valid sensors detected"))
    selectInput("selected_measurement", NULL, choices = measurements)
  })
  
  output$plot_selected <- renderPlotly({
    req(input$selected_measurement)
    df <- safe_valid(readings_c()) |>
      filter(measurement == input$selected_measurement) |>
      arrange(datetime)
    if (!has_data(df)) return(plotly_empty())
    c_hex <- sensor_color(input$selected_measurement)
    
    if (n_distinct(df$port_num) > 1) {
      df <- df |> mutate(port_desc = port_label(port_num))
      plot_ly(df, x = ~datetime, y = ~value, color = ~port_desc,
              type = "scatter", mode = "lines+markers",
              line = list(width = 2.5, shape = "spline", smoothing = 0.6),
              marker = list(size = 4),
              hovertemplate = "%{x|%b %d, %H:%M}<br><b>%{y:.2f}</b><extra>%{fullData.name}</extra>") |>
        plot_theme() |>
        layout(xaxis = list(title = "Time (Asia/Colombo)"),
               yaxis = list(title = df$unit[1] %||% "", rangemode = "normal"),
               legend = list(title = list(text = "Sensor / Depth")))
    } else {
      plot_ly(df, x = ~datetime, y = ~value, type = "scatter", mode = "lines",
              line = list(color = c_hex, width = 2.8, shape = "spline", smoothing = 0.6),
              fill = "tozeroy",
              fillcolor = hex_to_rgba(c_hex, 0.18),
              hovertemplate = "%{x|%b %d, %H:%M}<br><b>%{y:.2f}</b> %{text}<extra></extra>",
              text = ~unit) |>
        plot_theme() |>
        layout(xaxis = list(title = "Time (Asia/Colombo)"),
               yaxis = list(title = df$unit[1] %||% "", rangemode = "normal"))
    }
  })
  
  # ---- Raw table ----
  output$raw_table <- renderDT({
    df <- readings_c()
    if (!has_data(df)) {
      return(datatable(tibble(Message = "No data yet"),
                       options = list(dom = "t"), rownames = FALSE))
    }
    df <- df |>
      arrange(desc(datetime)) |>
      mutate(datetime = format(datetime, "%Y-%m-%d %H:%M:%S")) |>
      select(any_of(c("datetime", "device_id", "port_num", "sensor_name",
                      "measurement", "value", "unit", "error_code")))
    datatable(df, options = list(pageLength = 25, scrollX = TRUE), rownames = FALSE,
              caption = "All timestamps in Asia/Colombo (UTC+5:30)")
  })
  
  output$download_csv <- downloadHandler(
    filename = function() {
      sprintf("zentra_%s_%s_colombo.csv", input$device_id,
              format(now(tzone = TZ_DISPLAY), "%Y%m%d_%H%M"))
    },
    content = function(file) {
      df <- readings_c()
      if (!has_data(df)) {
        write.csv(tibble(Message = "No data"), file, row.names = FALSE)
        return()
      }
      df |>
        mutate(datetime = format(datetime, "%Y-%m-%d %H:%M:%S")) |>
        write.csv(file, row.names = FALSE)
    }
  )
  
  output$api_status <- renderText({
    sprintf(
      "Status:       %s\nLast updated: %s\nTimezone:     %s (UTC+5:30)\nDevice:       %s\nRows:         %d",
      fetch_status(),
      if (is.null(last_updated())) "never" else format(last_updated(), "%Y-%m-%d %H:%M:%S"),
      TZ_DISPLAY,
      input$device_id,
      nrow(readings_c())
    )
  })
  
  output$calibration_summary_box <- renderUI({
    fc <- forecast_val()
    if (is.null(fc) || !isTRUE(fc$is_calibrated)) {
      return(p(style = "color: var(--text-muted); font-size: 13px;",
               "Station calibration will activate automatically once at least 4 overlapping hours of ZENTRA ATMOS 41 and Open-Meteo NWP data are loaded."))
    }
    div(class = "skill-card",
        tags$strong(style = "color:#f8fafc;", "ATMOS 41 Gen 2 Local Forecast Calibration Active"),
        div(class = "skill-grid",
            div(class = "skill-item", "Matched Hours: ", tags$strong(fc$calibration_points)),
            div(class = "skill-item", "Mean Bias: ", tags$strong(sprintf("%+.2f°C", fc$calibration_bias))),
            div(class = "skill-item", "NWP RMSE: ", tags$strong(sprintf("%.2f°C", fc$calibration_rmse)))
        ))
  })
  # ---- Station Team Members (Edit names, roles, summaries & drop photos in www/) ----
  team_members <- list(
    list(
      num     = 1,
      name    = "Member 1",
      role    = "Station Lead & Maintainer",
      photo   = "member1.jpg",
      summary = "Oversees the Ariviyal Nagar Weather Station operations, data quality, and dashboard development."
    ),
    list(
      num     = 2,
      name    = "Member 2",
      role    = "Sensor & Hardware Engineer",
      photo   = "member2.jpg",
      summary = "Handles ATMOS 41 Gen 2 installation, field calibration, power supply, and routine hardware maintenance."
    ),
    list(
      num     = 3,
      name    = "Member 3",
      role    = "Data & Analytics Specialist",
      photo   = "member3.jpg",
      summary = "Manages ZENTRA Cloud telemetry pipelines, historical archiving, and forecast verification analytics."
    ),
    list(
      num     = 4,
      name    = "Member 4",
      role    = "Meteorology & Research Associate",
      photo   = "member4.jpg",
      summary = "Analyzes local Northern Province weather patterns, rainfall trends, and microclimate observations."
    ),
    list(
      num     = 5,
      name    = "Member 5",
      role    = "Field Operations & Support",
      photo   = "member5.jpg",
      summary = "Coordinates site inspections, community weather reporting, and station outreach activities."
    )
  )
  
  output$team_cards_ui <- renderUI({
    cards <- lapply(team_members, function(m) {
      img_path <- file.path("www", m$photo)
      has_photo <- file.exists(img_path)
      avatar_el <- if (has_photo) {
        tags$img(
          src = m$photo,
          alt = m$name,
          style = "width:96px; height:96px; border-radius:50%; object-fit:cover; border:3px solid #38bdf8; margin:0 auto 12px; display:block;"
        )
      } else {
        tags$div(
          style = "width:96px; height:96px; border-radius:50%; background:linear-gradient(135deg,#0ea5e9,#1e3a8a); color:#f8fafc; font-size:32px; font-weight:700; display:flex; align-items:center; justify-content:center; margin:0 auto 12px; border:3px solid #38bdf8;",
          m$num
        )
      }
      column(
        width = 12, sm = 6, md = 4,
        style = "margin-bottom: 16px;",
        div(
          class = "metric-card",
          style = "text-align:center; padding:22px 18px; border-left:none; border-top:3px solid #38bdf8; height:100%;",
          avatar_el,
          tags$h4(style = "margin:0 0 4px; color:#f8fafc; font-weight:700;", m$name),
          tags$div(style = "font-size:12px; font-weight:600; color:#38bdf8; margin-bottom:10px;", m$role),
          tags$p(style = "font-size:13px; color:#cbd5e1; line-height:1.5; margin:0;", m$summary)
        )
      )
    })
    fluidRow(cards)
  })

}

shinyApp(ui, server)
