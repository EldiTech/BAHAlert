# BahaAlert PH — Smart City Flood Risk & Evacuation Dashboard

An R Shiny dashboard for flood-risk monitoring and evacuation planning in **Quezon City, Philippines**, built on real public hazard and census datasets (Project NOAH, PHIVOLCS, PAGASA, PSA).

## Features

| Tab | What it shows |
|---|---|
| **Overview** | KPI cards (active warnings, affected barangays, evac centers, population at risk) + a per-barangay **Composite Risk Index** ranking (flood-zone proximity × census vulnerability) |
| **Heatmap** | Dark leaflet map with 5 toggleable layers: Flood Risk, Earthquake Zones, Landslide, Population Density, Storm Surge (flies to the Quezon Province coast) |
| **Flood Monitor** | Filterable table of the 20 most vulnerable barangays with water levels and statuses |
| **Alerts** | Emergency alert feed grounded in the real datasets, filterable by severity |
| **Risk Analysis** | Flood risk by scenario, river level trends, storm surge hazard by advisory level, overall city risk gauge, 48-hour forecast |
| **Evacuation** | Evacuation center map (markers colored by status), capacity/occupancy cards, recommended routes per barangay |

## Requirements

R ≥ 4.0 with these packages:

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
www/            styles.css, clock.js (static assets)
data/           cleaned datasets (see below)
scripts/        Figures.R (report figures), prep_earthquakes.R
output/         generated report figures and tables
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

## Scripts

```sh
Rscript scripts/Figures.R           # regenerate report figures into output/
Rscript scripts/prep_earthquakes.R  # re-derive data/earthquakes_qc.csv from the full catalog
```

Both must be run from the project root.
