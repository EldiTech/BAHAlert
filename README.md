# BahaAlert PH — Smart City Flood Risk & Evacuation Dashboard

An R Shiny dashboard for flood-risk monitoring and evacuation planning in **Quezon City, Philippines**, built on real public hazard and census datasets (Project NOAH, PHIVOLCS, PAGASA, PSA).

## Features

| Tab | What it shows |
|---|---|
| **Overview** | KPI cards (active warnings, affected barangays, evac centers, population at risk) + a per-barangay **Composite Risk Index** ranking (flood-zone proximity × census vulnerability) |
| **Heatmap** | Dark leaflet map with 5 toggleable layers: Flood Risk, Earthquake Zones, Landslide, Population Density, Storm Surge (flies to the Quezon Province coast) |
| **Flood Monitor** | Filterable table of the 20 most vulnerable barangays with water levels and statuses |
| **Live Monitor** | Real-time feeds on their own tab: current Quezon City weather + PAGASA-coded rainfall advisory, hourly rainfall chart, coastal wave/surge proxy, and USGS earthquakes from the last 24 h (auto-refreshed every 10 min) |
| **Alerts** | Emergency alert feed grounded in the real datasets, filterable by severity |
| **Risk Analysis** | Flood risk by scenario, river level trends, storm surge hazard by advisory level, overall city risk gauge, 48-hour forecast |
| **Evacuation** | Evacuation center map (markers colored by status), capacity/occupancy cards, recommended routes per barangay |

## Requirements

R ≥ 4.0. Package versions are pinned with [renv](https://rstudio.github.io/renv/) — from the project root, restore the exact recorded versions with:

```r
install.packages("renv")  # once
renv::restore()
```

or install the packages manually:

```r
install.packages(c(
  "shiny", "shinydashboard", "shinyjs",   # app framework
  "leaflet", "DT", "plotly",              # maps, tables, charts
  "dplyr", "ggplot2", "tidyr", "ggrepel"  # report figures only (scripts/Figures.R)
))
```

## Running the app

From the project root:

```r
shiny::runApp()
```

or from a terminal:

```sh
Rscript -e "shiny::runApp('.', port = 4242)"
```

then open http://127.0.0.1:4242. In RStudio, open `app.R` and click **Run App**.

## Project structure

```
app.R           entry point
global.R        libraries + data_dir, sources data_prep.R
ui.R            dashboard layout
server.R        outputs and observers
data_prep.R     loads CSVs, computes risk scores, builds alerts
live_feeds.R    live weather/marine/earthquake fetchers (Open-Meteo, USGS)
live_monitor.R  Live Monitor tab — UI + render logic for the live feeds
www/            styles.css, clock.js (static assets)
data/           cleaned datasets (see below)
scripts/        Figures.R (report figures), prep_earthquakes.R
output/         generated report figures and tables
renv.lock       pinned package versions (renv::restore())
```

## Data

| File | Source | Used for |
|---|---|---|
| `quezon_city_flood_cleaned.csv` | Project NOAH | flood layers, risk scores, forecast, alerts |
| `quezon_city_landslide_cleaned.csv` | Project NOAH | landslide layer + alert |
| `quezon_city_population_cleaned.csv` | PSA census | vulnerability scores, KPIs, density layer |
| `earthquakes_phivolcs_clean.csv` | PHIVOLCS | source catalog for `prep_earthquakes.R` and Figure 4.3 |
| `earthquakes_qc.csv` | derived | the quakes the app actually displays |
| `quezon_stormsurge_cleaned.csv` | PAGASA | storm surge layer, chart, alert |

Values with no public sensor feed (river levels, live water levels, evacuation occupancy) are mock data generated reproducibly with `set.seed(42)`.

### Live feeds (no API key required)

The **Live Monitor** tab pulls three live sources at startup and every 10 minutes (manual **REFRESH** button available):

| Feed | Source | Shown as |
|---|---|---|
| Current weather + 24-h rainfall forecast for Quezon City | [Open-Meteo](https://open-meteo.com/) | weather panel with metric grid, PAGASA color-coded rainfall advisory pill (yellow ≥ 7.5, orange ≥ 15, red ≥ 30 mm/h), and an hourly rainfall chart |
| Significant wave height off the Quezon Province coast | [Open-Meteo Marine](https://open-meteo.com/en/docs/marine-weather-api) | coastal conditions panel with an approximate SSA storm-surge proxy badge |
| M2.5+ earthquakes in the Philippine region, last 24 h | [USGS](https://earthquake.usgs.gov/fdsnws/event/1/) | quake list, strongest first, magnitude badge colored by severity (< M4.5 cyan, ≥ M4.5 amber, ≥ M6 red) |

Live rainfall also feeds the Risk Analysis tab (live-adjusted risk scores, gauge, and 48-h forecast). If the machine is offline the feeds fail silently — the Live Monitor panels show an offline message and the rest of the dashboard runs on the datasets alone. The Alerts tab is dataset-only by design.

## Scripts

```sh
Rscript scripts/Figures.R           # regenerate report figures into output/
Rscript scripts/prep_earthquakes.R  # re-derive data/earthquakes_qc.csv from the full catalog
```

Both must be run from the project root.
