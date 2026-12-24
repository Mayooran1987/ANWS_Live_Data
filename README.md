[![Weather Alerts Checker](https://github.com/Mayooran1987/ANWS_Live_Data/actions/workflows/weather_alerts.yml/badge.svg)](https://github.com/Mayooran1987/ANWS_Live_Data/actions/workflows/weather_alerts.yml)
[![Docker Image CI](https://github.com/Mayooran1987/ANWS_Live_Data/actions/workflows/docker-image.yml/badge.svg)](https://github.com/Mayooran1987/ANWS_Live_Data/actions/workflows/docker-image.yml)[![Weather Alerts Checker](https://github.com/Mayooran1987/ANWS_Live_Data/actions/workflows/weather_alerts.yml/badge.svg)](https://github.com/Mayooran1987/ANWS_Live_Data/actions/workflows/weather_alerts.yml)
[![Live App](https://img.shields.io/badge/Live%20App-shinyapps.io-0ea5e9?style=for-the-badge&logo=r&logoColor=white)](https://drtmayooran.shinyapps.io/ANWS_Live_Data)
[![R Shiny](https://img.shields.io/badge/Built%20with-R%20Shiny-276DC3?style=for-the-badge&logo=r&logoColor=white)](https://shiny.posit.co/)
[![Data Source](https://img.shields.io/badge/Telemetry-ZENTRA%20Cloud-22c55e?style=for-the-badge)](https://zentracloud.com/)
[![Forecast](https://img.shields.io/badge/Forecast-Open--Meteo-f59e0b?style=for-the-badge)](https://open-meteo.com/)
# ANWS Weather — Ariviyal Nagar Weather Station Dashboard



A live, mobile-friendly **R Shiny** weather dashboard and Progressive Web App (PWA) for the **Ariviyal Nagar Weather Station (`z6-22839`)** in Northern Province, Sri Lanka (`9.3183°N, 80.3999°E`). All timestamps are displayed in **Colombo Time (`Asia/Colombo`, UTC+5:30)**.

---

## Live Application

**Access the live dashboard:** [https://drtmayooran.shinyapps.io/ANWS_Live_Data](https://drtmayooran.shinyapps.io/ANWS_Live_Data)

* **Mini Widget Mode:** Append `?mode=widget` to the URL for a compact live station display.
* **Direct Tab Links:** Use `?tab=dash`, `?tab=charts`, `?tab=analytics`, `?tab=raw`, `?tab=team`, `?tab=manual`, or `?tab=config`.

---

## Key Features

### Multi-Location Support (Northern Province, Sri Lanka)
Use the compact **Location selector** in the top-right header bar to switch seamlessly between:
* **Ariviyal Nagar (Station) — Default:** Real-time **ZENTRA Cloud** telemetry (`ATMOS 41 Gen 2` & `TEROS 12`) paired with a **hybrid station-calibrated Open-Meteo forecast** (diurnal bias correction + decaying persistence).
* **Other Northern Province Locations:** *Kilinochchi, Jaffna, Point Pedro, Chavakachcheri, Mullaitivu, Vavuniya,* and *Mannar* powered by **Open-Meteo** (current conditions, hourly forecast, 5-day outlook, UV Index, Air Quality Index, alerts, charts, analytics, and centered Windy map).

### Dashboard Tabs
* **Today:**
  * Animated **Right Now** weather card (temperature, feels-like, humidity, wind, rain, UV index)
  * **24-Hour Hourly Forecast** & **5-Day Outlook**
  * **UV Index & Sun Protection** and **Air Quality & Pollution Index (AQI)** (US/EU AQI, PM2.5, PM10, O₃, NO₂, SO₂, CO)
  * **Station Weather Alerts & Advisories** (Heat, Rain, UV, Fog/Dew Point, Wind/Gusts, Lightning & Soil) — dynamically labeled *ZENTRA Cloud* for the station and *Open-Meteo* for other towns
  * **Activity & Field Forecast** (Running, Field Irrigation, Laundry & Drying, Commuting, Sky & Photography)
  * **Live Weather Pattern & Radar** (Windy animated layers + Leaflet RainViewer radar loop)
  * **TEROS 12 Soil Moisture Profile** (10 cm, 20 cm, 30 cm depths) & **Short-Term Return Level Summary**
* **Charts:**
  * **Forecast Verification Plot** (ATMOS 41 Observed vs. Raw NWP vs. Station-Calibrated Forecast; dynamically switches to Open-Meteo for other locations)
  * **Primary Air Temperature Trend** with 6h / 24h / All range selectors
  * **All Measurements Small Multiples** & **Single Sensor Detail** selector
* **Analytics:**
  * **Diurnal Profile** (hour-of-day average & range) & **Daily Min/Mean/Max Envelope**
  * **Measurement Heatmap** (Day × Hour), **Value Distribution Histogram**, & **Temperature vs Humidity Scatter**
  * **Short-Term Return Level & Return Period** (empirical Weibull plotting positions + Gumbel extreme-value fit)
  * **Live Comfort & Status Gauges** (Air Temp, Humidity, Soil VWC)
* **Raw Data:** Searchable reading table with one-click **CSV Export**.
* **Team, User Manual & Settings:** Station team profiles, full technical documentation (including embedded PDF manual), API key setup, history window (`12–720 h`), and auto-refresh interval.

### Progressive Web App (PWA) & Caching
* Installable on **Android**, **iOS**, and **Desktop** via `manifest.json` and `sw.js` with an in-app **"Update Now"** banner.
* **ZENTRA Cloud Rate-Limit Protection:** 90-second shared cache prevents HTTP `429` errors across concurrent users.
* **Per-Location Open-Meteo Caching:** 20 minutes for forecasts and 30 minutes for UV/AQI.

---

## Hardware & Sensor Mapping

| Port | Sensor | Measurements |
| :--- | :--- | :--- |
| **Port 1** | **METER ATMOS 41 Gen 2** | Air temperature, relative humidity, vapor pressure, barometric pressure, solar radiation, precipitation, wind speed & gusts, lightning strikes |
| **Port 2** | **METER TEROS 12 (10 cm)** | Shallow soil moisture (VWC, m³/m³), soil temperature (°C), bulk EC |
| **Port 3** | **METER TEROS 12 (20 cm)** | Mid-depth soil moisture (VWC, m³/m³), soil temperature (°C), bulk EC |
| **Port 4** | **METER TEROS 12 (30 cm)** | Deep soil moisture (VWC, m³/m³), soil temperature (°C), bulk EC |

---

## Project Structure

```text
├── app.R                      # Main Shiny UI & Server logic
├── weather_alerts_checker.R   # Optional background alert checker template
├── R/
│   ├── data.R                 # ZENTRA Cloud & Open-Meteo data helpers
│   └── theme.R                # UI theme, color palettes & Plotly styling
└── www/
    ├── custom.css             # Dark glassmorphism styles & responsive layout
    ├── manifest.json          # PWA manifest & quick-launch shortcuts
    └── sw.js                  # Service worker for caching & updates
```

---

## Running Locally

1. **Install required R packages:**
   ```r
   install.packages(c(
     "shiny", "shinydashboard", "bslib", "dplyr", "lubridate",
     "plotly", "DT", "tibble", "jsonlite", "httr", "leaflet"
   ))
   # Install zentraR if not already installed
   ```

2. **Configure your ZENTRA Cloud API key:**
   Add your key to `.Renviron` (or enter it in the **Settings** tab):
   ```env
   ZENTRACLOUD_API_KEY=your_api_key_here
   ```

3. **Launch the app:**
   ```r
   shiny::runApp()
   ```

---

## Developer & Maintainer

**Dr T. Mayooran**  
Email: [mayooran@eng.jfn.ac.lk](mailto:mayooran@eng.jfn.ac.lk)  
Ariviyal Nagar Weather Station • Northern Province, Sri Lanka
