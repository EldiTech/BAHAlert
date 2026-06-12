---
name: project-bahaalert
description: BahaAlert PH — multi-phase R Shiny flood risk dashboard build context
metadata: 
  node_type: memory
  type: project
  originSessionId: 2e0963df-8824-4e8f-9342-06326219cd24
---

BahaAlert PH is a Smart City Flood Risk & Evacuation Dashboard built in R Shiny. Originally a single-file mock-data demo; now split into app.R / global.R / ui.R / server.R / data_prep.R and driven primarily by **real cleaned datasets** in `data/`, with mock data only where no sensor data exists.

## Project layout
```
app.R          — entry point (guards against double-sourcing global.R under runApp)
global.R       — libraries, data_dir <- "data", sources data_prep.R
ui.R           — layout only; CSS/JS extracted to www/
server.R       — outputs + observers; shared add_dark_tiles() basemap helper
data_prep.R    — loads CSVs, computes risk scores, builds alerts/popups/gauge HTML
www/           — styles.css (full dark theme), clock.js (live navbar clock)
data/          — flood, landslide, population, earthquake, storm surge CSVs
scripts/       — Figures.R (report figures), prep_earthquakes.R (run from project root)
output/        — generated figure_4_1..3.png + table_4_1.csv
README.md      — setup/run instructions and data source table
```

## Stack
- Framework: R Shiny + shinydashboard
- Allowed packages: shiny, shinydashboard, fresh, shinyjs, leaflet, plotly, DT, shinyWidgets (Figures.R additionally uses dplyr, ggplot2, tidyr, ggrepel)
- Fonts: Syne (headings) + IBM Plex Mono (data) via Google Fonts

## Theme colors
- Background: #0a0f1e (deep navy)
- Cards/panels: #111827
- Critical/alerts: #e63946 (red)
- Warnings: #f4a261 (amber)
- Safe/data: #48cae4 (cyan)
- Success: #2dc653 (green)
- Nav/header bg: #060b18

## Data sources (real, in data/)
- `quezon_city_flood_cleaned.csv` — Project NOAH flood hazard zones (return period × depth class); drives heatmap flood markers, risk bar chart, gauge, forecast table, flood alerts
- `quezon_city_landslide_cleaned.csv` — landslide hazard zones; drives heatmap Landslide layer + alert
- `quezon_city_population_cleaned.csv` — PSA census per barangay; drives vulnerability scores, flood-monitor barangay list, population density layer, KPI counts
- `earthquakes_phivolcs_clean.csv` — full PHIVOLCS catalog (16 MB); read ONLY by scripts (prep_earthquakes.R, Figures.R), never by the app
- `earthquakes_qc.csv` — derived 8-quake extract the app displays (regenerate via `Rscript scripts/prep_earthquakes.R`; data_prep.R stops with a pointer if missing)
- `quezon_stormsurge_cleaned.csv` — PAGASA storm surge advisories SSA1–4 × hazard class 1–3 for Quezon Province coast; drives heatmap Storm Surge layer, surge bar chart, surge alert

Still mock (set.seed(42)): river level trends, flood-monitor water levels/trends/timestamps, evacuation center occupancy, evacuation routes.

## Tabs (all built)
- **Overview** — 4 KPI cards computed from real data (critical zone count, barangay count, open evac centers, vulnerable population) + Priority Barangays table: composite risk = 0.5 × flood-zone proximity (distance from barangay centroid to nearest critical flood zone, rescaled) + 0.5 × vulnerability score. 11 rows — "Novaliches" in bgy_coords never matches a census barangay (it's a district), pre-existing merge quirk
- **Heatmap** — dark Carto leaflet, 5 pill-toggled layers: Flood Risk, Earthquake Zones, Landslide, Population Density, Storm Surge. Flood/landslide/surge zones render as bbox `addRectangles` (real extents); earthquakes/population stay circle markers. Default view is `fitBounds(120.95, 14.33, 121.16, 14.79)` — the flood zones at ~14.37°N were off-screen under the old `setView` zoom-12 Metro Manila center. Toggles run through one generic observer loop (`local({})` closure pattern); the Storm Surge toggle additionally `flyToBounds` the Quezon Province coast and flies back on hide
- **Flood Monitor** — barangay/risk-filtered DT of top-20 vulnerable barangays
- **Alerts** — 7 data-grounded alert cards (2 critical, 3 warning incl. storm surge SSA4, 2 info), filter bar via reactiveVal. ACKNOWLEDGE is functional: `acked_alerts` reactiveVal of master-list indices; acked cards dim and show a green done tag. Ack button ids use the alert's index in the master `alerts` list (NOT the filtered position — that was a bug)
- **Risk Analysis** — flood risk bar, river trend lines, storm surge grouped bar (SSA1–4 × Low/Med/High), SVG half-arc gauge, 48-hr forecast DT
- **Evacuation** — stat cards, evac center map (awesome markers colored by status + optional pop density), center status cards with occupancy bars, route selector + route card. Selecting a barangay draws a dashed cyan polyline + origin dot on the map (group "Route", cleared/redrawn per selection, `flyToBounds` to fit); evac_routes entries carry origin/dest coords. Emergency modal via navbar button + shinyjs show/hide

## Key implementation notes
- Navbar city selector: native HTML `<select>` (not Shiny `selectInput`) — avoids styling conflicts in header; only Quezon City is enabled (others disabled "(soon)" since all data is QC)
- Population radius: manual rescale formula `5 + 14 * (x - min) / range`, no `scales` package
- Layer/filter toggles: `shinyjs::addClass`/`removeClass` on `actionButton` IDs; loops over buttons need `local({})` to capture closures
- All marker popups built with `popup_html()` helper (data_prep.R) — dark wrapper, vectorized
- Both maps use `add_dark_tiles()` helper (server.R) — Carto dark_all tiles, subdomains "abcd"
- DT dark theme: scoped CSS in www/styles.css, shared selectors for `#flood_table` + `#forecast_table`
- `check.names = FALSE` in data.frames preserves spaced column names for `formatStyle`
- Gauge SVG: `pathLength="100"` normalizes arc; `stroke-dasharray="score 100"` fills proportionally
- Surge risk score: `rescale_0_100(hazard_class * advisory_weight)` where weight = SSA number × 0.25
- Figures.R must be run from the project root (`Rscript scripts/Figures.R`); reads data/, writes output/
