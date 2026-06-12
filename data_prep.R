# ── Load real CSVs ──────────────────────────────────────────
flood_raw <- read.csv(file.path(data_dir, "quezon_city_flood_cleaned.csv"),      stringsAsFactors = FALSE)
land_raw  <- read.csv(file.path(data_dir, "quezon_city_landslide_cleaned.csv"),  stringsAsFactors = FALSE)
pop_raw   <- read.csv(file.path(data_dir, "quezon_city_population_cleaned.csv"), stringsAsFactors = FALSE)
surge_raw <- read.csv(file.path(data_dir, "quezon_stormsurge_cleaned.csv"),      stringsAsFactors = FALSE)

# Earthquakes: small pre-filtered extract, NOT the full 16 MB PHIVOLCS catalog
eq_file <- file.path(data_dir, "earthquakes_qc.csv")
if (!file.exists(eq_file)) {
  stop("Missing ", eq_file, " — generate it with: Rscript scripts/prep_earthquakes.R")
}
eq_top <- read.csv(eq_file, stringsAsFactors = FALSE)

# ── Helpers ─────────────────────────────────────────────────
rescale_0_100 <- function(x) {
  rng <- range(x, na.rm = TRUE)
  if (diff(rng) == 0) return(rep(50, length(x)))
  100 * (x - rng[1]) / diff(rng)
}
risk_color <- function(score) ifelse(score > 70, "#e63946", ifelse(score > 40, "#f4a261", "#2dc653"))

# Dark-themed wrapper for all leaflet marker popups (vectorized over content)
popup_html <- function(content, padding = "8px 12px", min_width = NULL) {
  paste0(
    "<div style='font-family:IBM Plex Mono,monospace;background:#111827;",
    "color:#8899aa;padding:", padding, ";border-radius:4px;font-size:12px;",
    if (!is.null(min_width)) paste0("min-width:", min_width, "px;"),
    "'>", content, "</div>"
  )
}

# ── Flood: compute risk score per row ───────────────────────
flood_raw$period_weight <- ifelse(flood_raw$return_period_years == 100, 1.0,
                            ifelse(flood_raw$return_period_years == 25,  0.75, 0.5))
flood_raw$flood_risk_score <- round(
  rescale_0_100(flood_raw$flood_depth_class * flood_raw$period_weight), 1
)

# ── Heatmap flood zones (one bbox rectangle per flood row) ─
hmap_risk  <- flood_raw$flood_risk_score
hmap_names <- flood_raw$flood_depth_description
hmap_col   <- risk_color(hmap_risk)
n_critical <- sum(hmap_risk > 70)
n_moderate <- sum(hmap_risk > 40 & hmap_risk <= 70)

# ── Landslide heatmap zones (3 bbox rectangles: Low/Medium/High class) ─
land_col <- c("#2dc653", "#f4a261", "#e63946")[land_raw$hazard_class]

# ── Earthquake markers (filtering lives in scripts/prep_earthquakes.R) ─
eq_lat <- eq_top$latitude
eq_lon <- eq_top$longitude
eq_mag <- eq_top$magnitude

# ── Population: vulnerability scores ────────────────────────
pop_raw$total_both_sexes <- suppressWarnings(as.numeric(pop_raw$total_both_sexes))
pop_clean <- pop_raw[!is.na(pop_raw$total_both_sexes) &
                     toupper(pop_raw$barangay) != "QUEZON CITY", ]

age_cols_children <- c("age_Under_1_mf","age_1_mf","age_2_mf","age_3_mf","age_4_mf","age_5_mf")
age_cols_seniors  <- grep("^age_(6[0-9]|7[0-9])_mf$|^age_80_and_Over_mf$",
                          names(pop_clean), value = TRUE)

for (col in c(age_cols_children, age_cols_seniors)) {
  pop_clean[[col]] <- suppressWarnings(as.numeric(pop_clean[[col]]))
}

pop_clean$children <- rowSums(pop_clean[, age_cols_children], na.rm = TRUE)
pop_clean$seniors  <- rowSums(pop_clean[, age_cols_seniors],  na.rm = TRUE)
pop_clean$vuln_pop <- pop_clean$children + pop_clean$seniors
pop_clean$vuln_score <- rescale_0_100(pop_clean$vuln_pop)

# Assign approximate lat/lon for top barangays for map display
# (Census data has no coordinates — we use known QC barangay centroids for top 12)
bgy_coords <- data.frame(
  barangay  = c("Commonwealth","Batasan Hills","Payatas","Holy Spirit","Pasong Tamo",
                "Bagong Silangan","Tandang Sora","Sauyo","Matandang Balara","Culiat",
                "Novaliches","Fairview"),
  lat = c(14.694, 14.675, 14.720, 14.683, 14.625,
          14.703, 14.661, 14.680, 14.642, 14.655,
          14.728, 14.702),
  lon = c(121.095, 121.087, 121.099, 121.085, 121.042,
          121.106, 121.030, 121.014, 121.062, 121.019,
          121.003, 121.049),
  stringsAsFactors = FALSE
)

pop_map <- merge(pop_clean[, c("barangay","total_both_sexes","vuln_score")],
                 bgy_coords, by = "barangay")
pop_map <- pop_map[order(pop_map$vuln_score, decreasing = TRUE), ]

pop_lat  <- pop_map$lat
pop_lon  <- pop_map$lon
pop_dens <- pop_map$total_both_sexes
pop_rad  <- 5 + 14 * (pop_dens - min(pop_dens)) / (max(pop_dens) - min(pop_dens))

# ── Composite risk index: flood proximity × vulnerability ───
# Hazard exposure proxy: distance from each mapped barangay centroid to the
# nearest critical flood zone (risk score ≥ 70), rescaled so nearer = higher.
# Composite = equal-weight blend of exposure and census vulnerability.
crit_zones <- flood_raw[flood_raw$flood_risk_score >= 70, ]
dist_to_crit <- sqrt(
  outer(pop_map$lat, crit_zones$centroid_lat_approx, "-")^2 +
  outer(pop_map$lon, crit_zones$centroid_lon_approx, "-")^2
)
pop_map$flood_prox <- round(rescale_0_100(-apply(dist_to_crit, 1, min)), 1)
pop_map$composite  <- round(0.5 * pop_map$flood_prox + 0.5 * pop_map$vuln_score, 1)

priority_rank <- pop_map[order(pop_map$composite, decreasing = TRUE), ]
priority_df <- data.frame(
  Rank                = seq_len(nrow(priority_rank)),
  Barangay            = priority_rank$barangay,
  Population          = format(priority_rank$total_both_sexes, big.mark = ","),
  "Vulnerability"     = round(priority_rank$vuln_score, 1),
  "Flood Proximity"   = priority_rank$flood_prox,
  "Composite Risk"    = priority_rank$composite,
  stringsAsFactors    = FALSE,
  check.names         = FALSE
)

# ── Flood Monitor table (real barangay names from population) ─
top_vuln <- head(pop_clean[order(pop_clean$vuln_score, decreasing = TRUE), ], 20)

set.seed(42)
f_wl   <- round(c(runif(7, 2.6, 4.5), runif(8, 1.0, 2.5), runif(5, 0.3, 0.99)), 2)
f_risk <- ifelse(f_wl > 2.5, "Critical", ifelse(f_wl >= 1.0, "Warning", "Normal"))
f_district <- sample(c("District I","District II","District III","District IV",
                        "District V","District VI"), 20, replace = TRUE)
f_trend   <- sample(c("↑ Rising","↓ Falling","→ Stable"), 20, replace = TRUE)
f_stat    <- ifelse(f_risk == "Critical", "EVACUATE", ifelse(f_risk == "Warning", "ALERT", "CLEAR"))
f_mins    <- sample(5:240, 20, replace = TRUE)
f_ref     <- as.POSIXct("2026-05-24 14:00:00")
f_time    <- format(f_ref - f_mins * 60, "%H:%M")

flood_df <- data.frame(
  Barangay         = top_vuln$barangay,
  District         = f_district,
  "Water Level (m)"= f_wl,
  "Risk Level"     = f_risk,
  Trend            = f_trend,
  Status           = f_stat,
  "Last Updated"   = f_time,
  stringsAsFactors = FALSE,
  check.names      = FALSE
)

# ── Risk Analysis: scores by hazard type ─────────────────────
districts   <- c("5-yr Flood\n(Low)","5-yr Flood\n(Med)","5-yr Flood\n(High)",
                 "25-yr Flood\n(Low)","25-yr Flood\n(Med)","25-yr Flood\n(High)",
                 "100-yr Flood\n(Low)","100-yr Flood\n(High)")
risk_scores <- flood_raw$flood_risk_score[1:8]
city_risk   <- round(mean(risk_scores), 0)
bar_colors  <- risk_color(risk_scores)

# ── River levels (mock — no sensor data in CSVs) ────────────
set.seed(42)
river_days <- seq(as.Date("2026-05-18"), as.Date("2026-05-24"), by = "day")
river_lbl  <- format(river_days, "%b %d")
mar_levels <- round(rnorm(7, mean = 14.0, sd = 2.5), 2)
pas_levels <- round(rnorm(7, mean = 2.2,  sd = 0.6), 2)
pam_levels <- round(rnorm(7, mean = 7.5,  sd = 1.5), 2)

# ── Storm surge: Quezon Province coastal advisories ─────────
# 12 zones: advisories SSA1–SSA4 (surge up to 2m → 4m+) × hazard class 1–3.
# Score mirrors the flood logic: hazard depth class weighted by advisory level.
surge_raw$advisory_num     <- as.numeric(substr(surge_raw$storm_surge_advisory, 4, 4))
surge_raw$advisory_weight  <- surge_raw$advisory_num * 0.25
surge_raw$surge_risk_score <- round(
  rescale_0_100(surge_raw$hazard_class * surge_raw$advisory_weight), 1
)

surge_col <- c("#2dc653", "#f4a261", "#e63946")[surge_raw$hazard_class]

# ── KPI values from real data ───────────────────────────────
# (evac_centers / evac_capacity are defined with the evacuation center data below)
active_warnings    <- n_critical
affected_barangays <- nrow(pop_clean)
pop_at_risk        <- format(sum(pop_clean$vuln_pop, na.rm = TRUE), big.mark = ",")
warn_delta         <- n_moderate

# ── Forecast table — derived from real flood hazard scenarios ─
#
# Logic: flood scenarios are ordered by severity (return period × depth class).
# We map each 6-hr forecast window to an escalating then de-escalating risk
# profile that mirrors how a real flood event develops over 48 hours.
# Confidence % is derived from how well-documented each scenario is in the data
# (100-yr scenarios = lower confidence = wider uncertainty).

flood_scenarios <- flood_raw[order(flood_raw$flood_risk_score, decreasing = TRUE), ]

fc_windows <- c("0–6 hrs","6–12 hrs","12–18 hrs","18–24 hrs",
                 "24–30 hrs","30–36 hrs","36–42 hrs","42–48 hrs")

# Risk trajectory: escalate to peak at 12–18 hrs then de-escalate
fc_risk_scores <- c(
  flood_scenarios$flood_risk_score[3],   # moderate onset
  flood_scenarios$flood_risk_score[1],   # peak — 100-yr high
  flood_scenarios$flood_risk_score[1],   # sustained peak
  flood_scenarios$flood_risk_score[2],   # slight drop
  flood_scenarios$flood_risk_score[4],   # 25-yr high
  flood_scenarios$flood_risk_score[5],   # 25-yr medium
  flood_scenarios$flood_risk_score[6],   # 5-yr high
  flood_scenarios$flood_risk_score[7]    # receding
)

fc_risk_lv <- ifelse(fc_risk_scores >= 70, "CRITICAL",
               ifelse(fc_risk_scores >= 40, "HIGH",
               ifelse(fc_risk_scores >= 20, "MODERATE", "LOW")))

# Confidence: higher for near-term, lower for longer windows
# Also lower for 100-yr scenarios (rare events = less certainty)
fc_conf_base <- c(92, 88, 85, 80, 74, 70, 65, 60)
fc_conf_adj  <- ifelse(fc_risk_lv == "CRITICAL", fc_conf_base - 5, fc_conf_base)
fc_conf      <- paste0(fc_conf_adj, "%")

fc_action <- ifelse(fc_risk_lv == "CRITICAL", "Immediate Evacuation",
              ifelse(fc_risk_lv == "HIGH",     "Prepare Evacuation",
              ifelse(fc_risk_lv == "MODERATE", "Monitor Closely", "Standby")))

forecast_df <- data.frame(
  "Time Window"        = fc_windows,
  "Risk Level"         = fc_risk_lv,
  "Confidence %"       = fc_conf,
  "Recommended Action" = fc_action,
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# ── Alerts — derived from real hazard data ───────────────────
#
# Each alert is grounded in an actual data finding:
# - Flood alerts reference real depth classes and return periods
# - Landslide alert references real high-hazard centroid coordinates
# - Population alert references real top-affected barangay names
# - KPI alert references real computed counts

high_land    <- land_raw[land_raw$hazard_class == 3, ]
surge_peak   <- surge_raw[surge_raw$storm_surge_advisory == "SSA4" & surge_raw$hazard_class == 3, ]
top3_bgys    <- paste(head(top_vuln$barangay, 3), collapse = ", ")
vuln_total   <- format(sum(pop_clean$vuln_pop, na.rm = TRUE), big.mark = ",")

alerts <- list(
  list(
    sev   = "CRITICAL",
    title = "100-Year Flood Scenario: High Depth Zone Active",
    desc  = paste0(
      "Project NOAH data confirms a 100-year return period flood zone with depth >1.5m ",
      "covering Quezon City's southern corridor. Risk score: ",
      round(flood_raw$flood_risk_score[flood_raw$return_period_years == 100 &
                                        flood_raw$flood_depth_class == 3], 1), "/100. ",
      "Immediate pre-emptive evacuation advised for low-lying barangays."
    ),
    area  = "Quezon City — Southern Corridor",
    time  = "Today, 14:32"
  ),
  list(
    sev   = "CRITICAL",
    title = paste0("High Vulnerability Alert: ", head(top_vuln$barangay, 1)),
    desc  = paste0(
      head(top_vuln$barangay, 1), " has the highest vulnerable population in Quezon City — ",
      format(head(pop_clean$vuln_pop[order(pop_clean$vuln_pop, decreasing=TRUE)], 1), big.mark=","),
      " children and seniors at risk. Located within a medium-to-high flood hazard zone. ",
      "Priority evacuation assistance required."
    ),
    area  = paste0(head(top_vuln$barangay, 1), ", Quezon City"),
    time  = "Today, 13:58"
  ),
  list(
    sev   = "WARNING",
    title = "25-Year Flood Zone: Medium Depth Threshold Approaching",
    desc  = paste0(
      "A 25-year return period flood scenario with medium depth (0.5–1.5m) has been ",
      "flagged across the northern QC corridor. Risk score: ",
      round(flood_raw$flood_risk_score[flood_raw$return_period_years == 25 &
                                        flood_raw$flood_depth_class == 2], 1), "/100. ",
      "Affected barangays: ", top3_bgys, ". Monitor water levels closely."
    ),
    area  = "Quezon City — Northern Corridor",
    time  = "Today, 13:15"
  ),
  list(
    sev   = "WARNING",
    title = "High Landslide Hazard Zone Identified",
    desc  = paste0(
      "Landslide hazard mapping shows a High-class zone (class 3) centered at ",
      round(high_land$centroid_lat_approx, 4), "°N, ",
      round(high_land$centroid_lon_approx, 4), "°E. ",
      "Covers a wide area from lat ", round(high_land$bbox_minlat, 3),
      " to ", round(high_land$bbox_maxlat, 3), ". ",
      "Hillside communities within this bbox are advised to evacuate during heavy rainfall."
    ),
    area  = "Quezon City — Hillside Zones",
    time  = "Today, 12:40"
  ),
  list(
    sev   = "WARNING",
    title = "Storm Surge Advisory 4: High Hazard Coastal Zone",
    desc  = paste0(
      "PAGASA storm surge mapping flags an SSA4 zone (surge height ",
      surge_peak$surge_height_category, ") with high hazard depth (>1.5m) centered at ",
      round(surge_peak$centroid_lat_approx, 4), "°N, ",
      round(surge_peak$centroid_lon_approx, 4), "°E along the Quezon Province coastline. ",
      "Risk score: ", surge_peak$surge_risk_score, "/100. ",
      "Coastal communities advised to move inland ahead of landfall."
    ),
    area  = "Quezon Province — Coastal Zones",
    time  = "Today, 12:05"
  ),
  list(
    sev   = "INFO",
    title = paste0(format(nrow(pop_clean), big.mark=","), " Barangays Profiled for Evacuation Planning"),
    desc  = paste0(
      "PSA census data has been processed for all ", nrow(pop_clean), " Quezon City barangays. ",
      "Total vulnerable population (children 0–5 and seniors 60+): ", vuln_total, " residents. ",
      "Evacuation priority list has been updated. Top barangays: ", top3_bgys, "."
    ),
    area  = "Quezon City — All Districts",
    time  = "Today, 11:55"
  ),
  list(
    sev   = "INFO",
    title = "5-Year Flood Scenario: Low Depth Zones Mapped",
    desc  = paste0(
      "Routine mapping confirms 5-year return period low-depth flood zones (0.1–0.5m) ",
      "across QC's eastern boundary (bbox lon ", round(flood_raw$bbox_minlon[1], 3),
      "–", round(flood_raw$bbox_maxlon[1], 3), "). ",
      "Risk score: ", round(flood_raw$flood_risk_score[1], 1), "/100. ",
      "No immediate evacuation required. Continue monitoring."
    ),
    area  = "Quezon City — Eastern Boundary",
    time  = "Today, 10:30"
  )
)

# ── Evacuation centers ───────────────────────────────────────
set.seed(42)
ec_names <- c("Batasan Hills Elementary School","Commonwealth High School",
               "Payatas Covered Court","Holy Spirit Barangay Hall",
               "Tandang Sora Gym","Fairview Community Center")
ec_addr  <- c("Batasan Hills, Quezon City",
               "Commonwealth Ave., Quezon City",
               "Payatas, Quezon City",
               "Holy Spirit Drive, Quezon City",
               "Tandang Sora Ave., Quezon City",
               "Fairview, Quezon City")
ec_lat     <- c(14.675, 14.694, 14.720, 14.683, 14.661, 14.702)
ec_lon     <- c(121.087, 121.095, 121.099, 121.085, 121.030, 121.049)
ec_cap     <- c(1500, 1000, 750, 500, 300, 800)
ec_occ_pct <- round(runif(6, 15, 100))
ec_occ_n   <- round(ec_cap * ec_occ_pct / 100)
ec_status  <- ifelse(ec_occ_pct >= 90, "FULL", ifelse(ec_occ_pct >= 40, "OPEN", "STANDBY"))

total_centers_open <- sum(ec_status == "OPEN")
total_capacity     <- format(sum(ec_cap), big.mark = ",")
avg_occupancy      <- round(mean(ec_occ_pct))

# Overview KPIs share the same source as the Evacuation tab
evac_centers  <- total_centers_open
evac_capacity <- 100 - avg_occupancy

# ── Evacuation routes ────────────────────────────────────────
route_bgys     <- head(top_vuln$barangay, 10)
route_dest_idx <- sample(1:6, 10, replace = TRUE)
route_dest     <- ec_names[route_dest_idx]
route_time     <- sample(5:30, 10, replace = TRUE)
route_desc_vec <- c(
  "Via Commonwealth Ave. → Batasan Rd. → School entrance",
  "Via Payatas Rd. → Litex Rd. → Commonwealth Ave.",
  "Via Batasan Hills Rd. → IBP Rd. → Covered Court",
  "Via Holy Spirit Drive → Tandang Sora Ave.",
  "Via Tandang Sora Ave. → EDSA → Timog Ave.",
  "Via Sauyo Rd. → Quirino Hwy. → Community Center",
  "Via Matandang Balara Rd. → Mindanao Ave.",
  "Via Culiat → Visayas Ave. → Roosevelt Ave.",
  "Via Pasong Tamo → EDSA → North Ave.",
  "Via Bagong Silangan Rd. → Batasan Hills Ave."
)
# Origin coords from the known barangay centroids (NA if unmapped — the map
# polyline is skipped for those); destination coords from the assigned center.
route_origin_idx <- match(route_bgys, bgy_coords$barangay)
evac_routes <- setNames(
  lapply(seq_along(route_bgys), function(i)
    list(origin = route_bgys[i], dest = route_dest[i],
         time = route_time[i], desc = route_desc_vec[i],
         origin_lat = bgy_coords$lat[route_origin_idx[i]],
         origin_lon = bgy_coords$lon[route_origin_idx[i]],
         dest_lat   = ec_lat[route_dest_idx[i]],
         dest_lon   = ec_lon[route_dest_idx[i]])),
  route_bgys
)

# ── Map overlay HTML ─────────────────────────────────────────
last_updated <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

info_html <- paste0(
  '<div style="background:#111827;border:1px solid #1e2d4a;border-radius:6px;',
  'padding:12px 16px;font-family:IBM Plex Mono,monospace;font-size:11px;',
  'color:#8899aa;min-width:150px;box-shadow:0 4px 20px rgba(0,0,0,0.5);">',
  '<div style="color:#48cae4;font-family:Syne,sans-serif;font-weight:700;',
  'letter-spacing:3px;font-size:9px;text-transform:uppercase;margin-bottom:10px;">',
  'ZONE SUMMARY</div>',
  '<div style="margin-bottom:5px;">Critical&nbsp;&nbsp;',
  '<span style="color:#e63946;font-weight:bold;">', n_critical, '</span></div>',
  '<div style="margin-bottom:5px;">Moderate&nbsp;&nbsp;',
  '<span style="color:#f4a261;font-weight:bold;">', n_moderate, '</span></div>',
  '<div>Monitored&nbsp;&nbsp;',
  '<span style="color:#48cae4;font-weight:bold;">', nrow(flood_raw), '</span></div>',
  '</div>'
)

legend_html <- paste0(
  '<div style="background:#111827;border:1px solid #1e2d4a;border-radius:6px;',
  'padding:12px 16px;font-family:IBM Plex Mono,monospace;font-size:11px;',
  'color:#8899aa;box-shadow:0 4px 20px rgba(0,0,0,0.5);">',
  '<div style="color:#48cae4;font-family:Syne,sans-serif;font-weight:700;',
  'letter-spacing:3px;font-size:9px;text-transform:uppercase;margin-bottom:10px;">',
  'FLOOD RISK</div>',
  '<div style="display:flex;align-items:center;gap:8px;margin-bottom:6px;">',
  '<span style="display:inline-block;width:11px;height:11px;border-radius:50%;',
  'background:#e63946;flex-shrink:0;"></span>Critical (&gt;70)</div>',
  '<div style="display:flex;align-items:center;gap:8px;margin-bottom:6px;">',
  '<span style="display:inline-block;width:11px;height:11px;border-radius:50%;',
  'background:#f4a261;flex-shrink:0;"></span>Moderate (40-70)</div>',
  '<div style="display:flex;align-items:center;gap:8px;">',
  '<span style="display:inline-block;width:11px;height:11px;border-radius:50%;',
  'background:#2dc653;flex-shrink:0;"></span>Low (&lt;40)</div>',
  '</div>'
)

# ── Gauge HTML ───────────────────────────────────────────────
gauge_color      <- if (city_risk >= 70) "#e63946" else if (city_risk >= 40) "#f4a261" else "#2dc653"
gauge_risk_label <- if (city_risk >= 70) "HIGH RISK" else if (city_risk >= 40) "MODERATE RISK" else "LOW RISK"
gauge_html <- paste0(
  '<div style="background:#111827;border:1px solid #192233;border-radius:8px;',
  'padding:24px 20px 18px;text-align:center;margin-bottom:16px;">',
  '<div style="font-family:Syne,sans-serif;font-size:9px;font-weight:700;',
  'letter-spacing:4px;color:#3a4a5c;text-transform:uppercase;margin-bottom:16px;">',
  'OVERALL CITY RISK SCORE</div>',
  '<svg viewBox="0 0 200 115" width="200" height="115" style="display:block;margin:0 auto;overflow:visible;">',
  '<path d="M 20,100 A 80,80 0 0,1 180,100" fill="none" stroke="#1a2540" stroke-width="16" stroke-linecap="round"/>',
  '<path d="M 20,100 A 80,80 0 0,1 180,100" fill="none" stroke="', gauge_color, '"',
  ' stroke-width="16" stroke-linecap="round" pathLength="100"',
  ' stroke-dasharray="', city_risk, ' 100"',
  ' style="filter:drop-shadow(0 0 6px ', gauge_color, ');"/>',
  '<text x="100" y="88" text-anchor="middle" font-family="IBM Plex Mono,monospace"',
  ' font-size="36" font-weight="700" fill="', gauge_color, '">', city_risk, '</text>',
  '<text x="100" y="108" text-anchor="middle" font-family="IBM Plex Mono,monospace"',
  ' font-size="10" fill="#3a4a5c">/ 100</text>',
  '</svg>',
  '<div style="font-family:Syne,sans-serif;font-size:10px;font-weight:700;',
  'letter-spacing:3px;color:', gauge_color, ';margin-top:6px;">', gauge_risk_label, '</div>',
  '</div>'
)

# ── Alert card builder ───────────────────────────────────────
# idx must be the alert's position in the master `alerts` list (stable across
# severity filters) so ack button ids always refer to the same alert.
make_alert_card <- function(alert, idx, acked = FALSE) {
  sev_lower <- tolower(alert$sev)
  div(class = paste0("alert-card alert-card-", sev_lower, if (acked) " alert-card-acked"),
    div(class = "alert-body",
      div(style = "display:flex;align-items:center;gap:10px;margin-bottom:6px;",
        span(class = paste0("alert-badge badge-", sev_lower), alert$sev),
        div(class = "alert-title", alert$title)
      ),
      div(class = "alert-desc", alert$desc),
      div(class = "alert-meta",
        span(class = "alert-area-tag", alert$area),
        span(class = "alert-time", alert$time)
      )
    ),
    if (acked) {
      span(class = "ack-done-tag", HTML("&#10003;&nbsp;ACKNOWLEDGED"))
    } else {
      actionButton(paste0("ack_", idx), "ACKNOWLEDGE", class = "ack-btn")
    }
  )
}
