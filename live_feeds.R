# ── Live feeds: Open-Meteo weather/marine + USGS earthquakes ──
# Free, no-API-key sources feeding the Live Monitor tab (live_monitor.R).
# Every fetch is wrapped in tryCatch so the app keeps working fully
# offline — the Live Monitor panels just show an offline message.
# jsonlite + curl are shiny dependencies, so no new packages are required.

LIVE_REFRESH_MS <- 10 * 60 * 1000  # re-poll the feeds every 10 minutes

QC_LAT <- 14.676
QC_LON <- 121.043

# Quezon Province Pacific coast (near Real/Infanta) — used for marine/surge data
QP_COAST_LAT <- 14.5
QP_COAST_LON <- 122.0

fetch_json <- function(u, timeout_s = 10) {
  tryCatch({
    res <- curl::curl_fetch_memory(u, handle = curl::new_handle(timeout = timeout_s))
    if (res$status_code != 200) return(NULL)
    jsonlite::fromJSON(rawToChar(res$content))
  }, error = function(e) NULL)
}

# WMO weather code (Open-Meteo `weather_code`) → human-readable condition
wmo_label <- function(code) {
  if (is.null(code) || is.na(code)) return("Unknown")
  if (code == 0) "Clear sky"
  else if (code <= 2) "Partly cloudy"
  else if (code == 3) "Overcast"
  else if (code %in% c(45, 48)) "Fog"
  else if (code <= 57) "Drizzle"
  else if (code <= 67) "Rain"
  else if (code <= 82) "Rain showers"
  else "Thunderstorm"
}

# Current conditions + next-24h rainfall outlook for Quezon City.
# Returns a list, or NULL if the feed is unreachable.
fetch_live_weather <- function() {
  u <- paste0(
    "https://api.open-meteo.com/v1/forecast?latitude=", QC_LAT,
    "&longitude=", QC_LON,
    "&current=temperature_2m,relative_humidity_2m,precipitation,weather_code,wind_speed_10m",
    "&hourly=precipitation,precipitation_probability",
    "&timezone=Asia%2FManila&forecast_days=3"
  )
  js <- fetch_json(u)
  if (is.null(js) || is.null(js$current)) return(NULL)

  hr_rain <- js$hourly$precipitation
  hr_prob <- js$hourly$precipitation_probability
  now_idx <- match(substr(js$current$time, 1, 13), substr(js$hourly$time, 1, 13))
  if (is.na(now_idx)) now_idx <- 1
  win <- now_idx:min(now_idx + 23, length(hr_rain))

  # Build 8 × 6-hour rainfall windows (48-hour forecast) for the forecast table
  n_hr <- length(hr_rain)
  rain_wins <- numeric(8)
  prob_wins <- numeric(8)
  for (b in seq_len(8)) {
    idx <- (now_idx + (b - 1) * 6):(now_idx + b * 6 - 1)
    idx <- idx[idx >= 1 & idx <= n_hr]
    rain_wins[b] <- if (length(idx)) mean(hr_rain[idx], na.rm = TRUE) else 0
    prob_wins[b] <- if (length(idx) && length(hr_prob) >= max(idx))
                      mean(hr_prob[idx], na.rm = TRUE) else 50
  }

  list(
    temp             = js$current$temperature_2m,
    humidity         = js$current$relative_humidity_2m,
    wind             = js$current$wind_speed_10m,
    precip_now       = js$current$precipitation,
    condition        = wmo_label(js$current$weather_code),
    rain_peak_mmh    = max(hr_rain[win], na.rm = TRUE),
    rain_total_24h   = sum(hr_rain[win], na.rm = TRUE),
    rain_prob_max    = if (length(hr_prob)) max(hr_prob[win], na.rm = TRUE) else NA,
    rain_windows_48h = rain_wins,
    prob_windows_48h = prob_wins,
    rain_series      = data.frame(
      time = js$hourly$time[win],
      mm   = hr_rain[win],
      stringsAsFactors = FALSE
    )
  )
}

# M2.5+ earthquakes in the Philippine region over the last 24 hours,
# strongest first. Returns a data.frame (0 rows if quiet), or NULL if
# the feed is unreachable.
fetch_live_quakes <- function() {
  start_utc <- format(Sys.time() - 24 * 3600, "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  u <- paste0(
    "https://earthquake.usgs.gov/fdsnws/event/1/query?format=geojson",
    "&minlatitude=4&maxlatitude=21&minlongitude=116&maxlongitude=128",
    "&minmagnitude=2.5&orderby=magnitude&limit=20&starttime=", start_utc
  )
  js <- fetch_json(u)
  if (is.null(js)) return(NULL)
  f <- js$features
  if (length(f) == 0) {
    return(data.frame(mag = numeric(0), place = character(0), id = character(0)))
  }
  coords <- f$geometry$coordinates
  data.frame(
    mag   = f$properties$mag,
    place = ifelse(is.na(f$properties$place), "Philippine region", f$properties$place),
    time  = as.POSIXct(f$properties$time / 1000, origin = "1970-01-01", tz = "Asia/Manila"),
    lon   = vapply(coords, function(p) p[1], numeric(1)),
    lat   = vapply(coords, function(p) p[2], numeric(1)),
    depth = vapply(coords, function(p) p[3], numeric(1)),
    id    = f$id,
    stringsAsFactors = FALSE
  )
}

# Live marine data for Quezon Province Pacific coast (storm surge proxy).
# Wave height is used as a proxy for SSA level — consult PAGASA for official
# advisories. Returns NULL if the feed is unreachable.
fetch_live_surge <- function() {
  u <- paste0(
    "https://marine-api.open-meteo.com/v1/marine?latitude=", QP_COAST_LAT,
    "&longitude=", QP_COAST_LON,
    "&current=wave_height,wind_wave_height",
    "&hourly=wave_height&forecast_days=2&timezone=Asia%2FManila"
  )
  js <- fetch_json(u)
  if (is.null(js) || is.null(js$current)) return(NULL)

  wh <- js$current$wave_height
  if (is.null(wh) || is.na(wh)) wh <- 0

  # Wave height → approximate SSA proxy
  # SSA1 <0.5 m | SSA2 0.5-1.5 m | SSA3 1.5-4 m | SSA4 >4 m
  ssa <- if (wh >= 4.0) 4L else if (wh >= 1.5) 3L else if (wh >= 0.5) 2L else 1L

  hr_wave <- js$hourly$wave_height
  peak_24h <- if (!is.null(hr_wave) && length(hr_wave) >= 24)
                max(hr_wave[1:24], na.rm = TRUE) else wh

  list(
    wave_now   = wh,
    wave_peak  = peak_24h,
    wind_wave  = js$current$wind_wave_height,
    ssa_active = ssa
  )
}

# Adjust base flood risk scores using current / forecast rainfall.
# Multipliers follow PAGASA hourly intensity thresholds.
live_flood_scores <- function(wx, base_scores) {
  if (is.null(wx)) return(base_scores)
  rain <- max(wx$precip_now, wx$rain_peak_mmh, na.rm = TRUE)
  mult <- if (rain >= 30)   1.80   # torrential (red)
          else if (rain >= 15) 1.50  # intense (orange)
          else if (rain >= 7.5) 1.25 # heavy (yellow)
          else if (rain >= 2)   1.10 # light-moderate
          else 0.90                  # dry / negligible
  pmin(100, round(base_scores * mult, 1))
}

# Generate alert cards from live feed data.
# Returns a list of alert dicts (id, sev, title, desc, area, time) — same
# structure as the static alerts in data_prep.R.  Returns NULL when all three
# feeds are unavailable so the caller can fall back to static alerts.
generate_alerts_from_live <- function(wx, quakes, surge) {
  if (is.null(wx) && is.null(quakes) && is.null(surge)) return(NULL)

  now_str <- format(Sys.time(), "Today, %H:%M")
  out <- list()

  # ── Weather / flood alerts ────────────────────────────────────────────────
  if (!is.null(wx)) {
    rain <- max(wx$precip_now, wx$rain_peak_mmh, na.rm = TRUE)

    if (rain >= 30) {
      out <- c(out, list(list(
        id    = "live_wx_critical",
        sev   = "CRITICAL",
        title = paste0("Torrential Rainfall Active — ", round(rain, 1), " mm/h"),
        desc  = paste0(
          "Open-Meteo reports torrential rainfall (", round(wx$precip_now, 1), " mm/h now, ",
          "peak ", round(wx$rain_peak_mmh, 1), " mm/h). ",
          "24-hour accumulated total: ", round(wx$rain_total_24h, 1), " mm. ",
          "Condition: ", wx$condition, ". Flood risk scores are elevated. ",
          "Immediate pre-emptive evacuation advised for low-lying barangays."
        ),
        area  = "Quezon City",
        time  = now_str
      )))
    } else if (rain >= 15) {
      out <- c(out, list(list(
        id    = "live_wx_warning",
        sev   = "WARNING",
        title = paste0("Intense Rainfall — ", round(rain, 1), " mm/h"),
        desc  = paste0(
          "Rainfall intensity has reached ", round(rain, 1), " mm/h (intense threshold). ",
          "24-hour total: ", round(wx$rain_total_24h, 1), " mm. ",
          "Condition: ", wx$condition, ". Flood risk scores are elevated 50%. ",
          "Prepare evacuation for high-risk barangays and monitor water levels closely."
        ),
        area  = "Quezon City",
        time  = now_str
      )))
    } else if (rain >= 7.5) {
      out <- c(out, list(list(
        id    = "live_wx_info",
        sev   = "INFO",
        title = paste0("Heavy Rainfall Advisory — ", round(rain, 1), " mm/h"),
        desc  = paste0(
          "Current rainfall is ", round(rain, 1), " mm/h (heavy threshold). ",
          "24-hour total: ", round(wx$rain_total_24h, 1), " mm. ",
          "Condition: ", wx$condition, ". Flood risk scores adjusted upward 25%. Standby."
        ),
        area  = "Quezon City",
        time  = now_str
      )))
    } else {
      out <- c(out, list(list(
        id    = "live_wx_normal",
        sev   = "INFO",
        title = paste0("Weather Normal — ", wx$condition),
        desc  = paste0(
          "Current rainfall: ", round(wx$precip_now, 1), " mm/h. ",
          "24-hour total: ", round(wx$rain_total_24h, 1), " mm. ",
          "Wind: ", round(wx$wind, 1), " km/h. Humidity: ", wx$humidity, "%. ",
          "No elevated flood risk from current weather."
        ),
        area  = "Quezon City",
        time  = now_str
      )))
    }
  }

  # ── Storm surge alerts ────────────────────────────────────────────────────
  if (!is.null(surge)) {
    ssa <- surge$ssa_active
    wh  <- round(surge$wave_now, 2)

    if (ssa >= 4) {
      out <- c(out, list(list(
        id    = "live_surge_critical",
        sev   = "CRITICAL",
        title = paste0("Storm Surge Advisory 4 — Wave Height ", wh, " m"),
        desc  = paste0(
          "SSA4 conditions detected: wave height ", wh, " m (>4 m threshold). ",
          "24-hour peak wave: ", round(surge$wave_peak, 2), " m. ",
          "Coastal communities along Quezon Province advised to move inland immediately."
        ),
        area  = "Quezon Province — Coastal Zones",
        time  = now_str
      )))
    } else if (ssa >= 3) {
      out <- c(out, list(list(
        id    = "live_surge_warning",
        sev   = "WARNING",
        title = paste0("Storm Surge Advisory 3 — Wave Height ", wh, " m"),
        desc  = paste0(
          "SSA3 conditions: wave height ", wh, " m (1.5–4 m range). ",
          "24-hour peak: ", round(surge$wave_peak, 2), " m. ",
          "Coastal barangays advised to prepare for possible surge. Monitor PAGASA advisories."
        ),
        area  = "Quezon Province — Coastal Zones",
        time  = now_str
      )))
    } else if (ssa >= 2) {
      out <- c(out, list(list(
        id    = "live_surge_info",
        sev   = "INFO",
        title = paste0("Coastal Advisory: Wave Height ", wh, " m (SSA2)"),
        desc  = paste0(
          "Wave height at ", wh, " m (0.5–1.5 m range, SSA2 proxy). ",
          "No immediate surge threat. Coastal monitoring active."
        ),
        area  = "Quezon Province — Coastal Zones",
        time  = now_str
      )))
    }
  }

  # ── Earthquake alerts ─────────────────────────────────────────────────────
  if (!is.null(quakes) && nrow(quakes) > 0) {
    top <- quakes[1, ]  # strongest quake (ordered by magnitude in fetch_live_quakes)
    mag <- top$mag

    if (mag >= 6.5) {
      out <- c(out, list(list(
        id    = "live_eq_critical",
        sev   = "CRITICAL",
        title = paste0("M", round(mag, 1), " Earthquake — ", top$place),
        desc  = paste0(
          "A magnitude ", round(mag, 1), " earthquake was recorded near ", top$place, ". ",
          "Depth: ", round(top$depth, 1), " km. Time: ", format(top$time, "%H:%M"), ". ",
          "Tsunami and structural damage risk is elevated. Follow PHIVOLCS advisories immediately."
        ),
        area  = "Philippine Region",
        time  = now_str
      )))
    } else if (mag >= 5.5) {
      out <- c(out, list(list(
        id    = "live_eq_warning",
        sev   = "WARNING",
        title = paste0("M", round(mag, 1), " Earthquake — ", top$place),
        desc  = paste0(
          "Magnitude ", round(mag, 1), " earthquake near ", top$place, ". ",
          "Depth: ", round(top$depth, 1), " km. Time: ", format(top$time, "%H:%M"), ". ",
          "Monitor for aftershocks. Check structures in high-hazard zones."
        ),
        area  = "Philippine Region",
        time  = now_str
      )))
    } else if (mag >= 4.0) {
      out <- c(out, list(list(
        id    = "live_eq_info",
        sev   = "INFO",
        title = paste0("M", round(mag, 1), " Earthquake Recorded — ", top$place),
        desc  = paste0(
          "Magnitude ", round(mag, 1), " earthquake recorded near ", top$place, ". ",
          "Depth: ", round(top$depth, 1), " km. No major threat expected. Monitoring continues."
        ),
        area  = "Philippine Region",
        time  = now_str
      )))
    }

    # Second significant quake if present and different severity bucket
    if (nrow(quakes) > 1) {
      second <- quakes[2, ]
      if (second$mag >= 4.0 && second$id != top$id) {
        out <- c(out, list(list(
          id    = paste0("live_eq_2_", gsub("[^a-z0-9]", "", tolower(second$id))),
          sev   = if (second$mag >= 5.5) "WARNING" else "INFO",
          title = paste0("M", round(second$mag, 1), " — ", second$place),
          desc  = paste0(
            "Additional seismic activity: M", round(second$mag, 1),
            " near ", second$place, " at depth ", round(second$depth, 1), " km."
          ),
          area  = "Philippine Region",
          time  = now_str
        )))
      }
    }
  }

  out
}

# Compare the previous live-feed snapshot to the latest one and return a list
# of change notices — one per value that moved, however slightly. Each notice
# is list(msg, type) where type is "message" | "warning" | "error" (mapped to
# Shiny's showNotification types). Returns an empty list on the first refresh
# (prev = NULL) so the app doesn't toast everything on initial load.
#
# A "snapshot" here is the trio (wx, quakes, surge) captured at one refresh.
live_change_notices <- function(prev, wx, quakes, surge) {
  if (is.null(prev)) return(list())
  out <- list()
  add <- function(msg, type = "message") out[[length(out) + 1]] <<- list(msg = msg, type = type)

  # numeric move detector: fires on any change >= tol, with a direction arrow
  moved <- function(old, new, tol) {
    if (is.null(old) || is.null(new) || is.na(old) || is.na(new)) return(FALSE)
    abs(new - old) >= tol
  }
  arrow <- function(old, new) if (new > old) "▲" else "▼"

  # ── Weather ────────────────────────────────────────────────────────────────
  pw <- prev$wx
  if (!is.null(pw) && !is.null(wx)) {
    if (moved(pw$temp, wx$temp, 0.3))
      add(paste0("Temperature ", arrow(pw$temp, wx$temp), " ",
                 round(pw$temp, 1), "°C → ", round(wx$temp, 1), "°C"))
    if (!identical(pw$condition, wx$condition))
      add(paste0("Weather condition changed: ", pw$condition, " → ", wx$condition))
    if (moved(pw$precip_now, wx$precip_now, 0.1))
      add(paste0("Rainfall now ", arrow(pw$precip_now, wx$precip_now), " ",
                 round(pw$precip_now, 1), " → ", round(wx$precip_now, 1), " mm/h"),
          type = if (wx$precip_now > pw$precip_now) "warning" else "message")
    if (moved(pw$rain_peak_mmh, wx$rain_peak_mmh, 0.5))
      add(paste0("24h rain peak ", arrow(pw$rain_peak_mmh, wx$rain_peak_mmh), " ",
                 round(pw$rain_peak_mmh, 1), " → ", round(wx$rain_peak_mmh, 1), " mm/h"))
    old_adv <- rain_advisory(pw$rain_peak_mmh)$lbl
    new_adv <- rain_advisory(wx$rain_peak_mmh)$lbl
    if (!identical(old_adv, new_adv))
      add(paste0("Rainfall advisory: ", old_adv, " → ", new_adv),
          type = if (wx$rain_peak_mmh > pw$rain_peak_mmh) "warning" else "message")
  } else if (is.null(pw) && !is.null(wx)) {
    add("Weather feed reconnected (Open-Meteo).")
  } else if (!is.null(pw) && is.null(wx)) {
    add("Weather feed went offline (Open-Meteo).", type = "error")
  }

  # ── Storm surge ────────────────────────────────────────────────────────────
  ps <- prev$surge
  if (!is.null(ps) && !is.null(surge)) {
    if (moved(ps$wave_now, surge$wave_now, 0.1))
      add(paste0("Wave height ", arrow(ps$wave_now, surge$wave_now), " ",
                 round(ps$wave_now, 2), " → ", round(surge$wave_now, 2), " m"),
          type = if (surge$wave_now > ps$wave_now) "warning" else "message")
    if (!identical(ps$ssa_active, surge$ssa_active)) {
      ssa_lbls <- c("SSA1", "SSA2", "SSA3", "SSA4")
      add(paste0("Surge proxy level: ", ssa_lbls[ps$ssa_active], " → ",
                 ssa_lbls[surge$ssa_active]),
          type = if (surge$ssa_active > ps$ssa_active) "warning" else "message")
    }
  } else if (is.null(ps) && !is.null(surge)) {
    add("Marine feed reconnected (Open-Meteo Marine).")
  } else if (!is.null(ps) && is.null(surge)) {
    add("Marine feed went offline (Open-Meteo Marine).", type = "error")
  }

  # ── Earthquakes ────────────────────────────────────────────────────────────
  pq <- prev$quakes
  if (!is.null(pq) && !is.null(quakes)) {
    new_ids <- setdiff(quakes$id, pq$id)
    if (length(new_ids) > 0) {
      for (qid in new_ids) {
        q <- quakes[quakes$id == qid, ][1, ]
        add(paste0("New quake: M", round(q$mag, 1), " — ", q$place),
            type = if (q$mag >= 5.5) "error" else if (q$mag >= 4) "warning" else "message")
      }
    }
    # strongest magnitude shifted without a new event (e.g. revised estimate)
    if (nrow(pq) > 0 && nrow(quakes) > 0 &&
        length(new_ids) == 0 && moved(pq$mag[1], quakes$mag[1], 0.1))
      add(paste0("Strongest quake revised: M", round(pq$mag[1], 1),
                 " → M", round(quakes$mag[1], 1)))
  } else if (is.null(pq) && !is.null(quakes)) {
    add("Earthquake feed reconnected (USGS).")
  } else if (!is.null(pq) && is.null(quakes)) {
    add("Earthquake feed went offline (USGS).", type = "error")
  }

  out
}

# Build a live 48-hour forecast table from Open-Meteo hourly precipitation.
# Risk levels follow PAGASA hourly rainfall thresholds (mm/h averages per block).
build_live_forecast <- function(wx) {
  if (is.null(wx) || is.null(wx$rain_windows_48h)) return(NULL)
  wins  <- c("0–6 hrs","6–12 hrs","12–18 hrs","18–24 hrs",
             "24–30 hrs","30–36 hrs","36–42 hrs","42–48 hrs")
  rain  <- wx$rain_windows_48h
  probs <- pmin(95, pmax(40, round(wx$prob_windows_48h)))
  rl    <- ifelse(rain >= 30, "CRITICAL",
           ifelse(rain >= 15, "HIGH",
           ifelse(rain >= 7.5, "MODERATE", "LOW")))
  act   <- ifelse(rl == "CRITICAL", "Immediate Evacuation",
           ifelse(rl == "HIGH",     "Prepare Evacuation",
           ifelse(rl == "MODERATE", "Monitor Closely", "Standby")))
  data.frame(
    "Time Window"        = wins,
    "Risk Level"         = rl,
    "Confidence %"       = paste0(probs, "%"),
    "Recommended Action" = act,
    stringsAsFactors = FALSE, check.names = FALSE
  )
}

