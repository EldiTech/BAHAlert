# ── Live Monitor tab: UI + outputs for the real-time feeds ──
# Live weather / marine / earthquake data renders here, on its own tab.
# The Alerts tab stays dataset-only. Fetchers live in live_feeds.R;
# server.R owns the reactiveVals and calls live_monitor_outputs().

# Severity colors shared with the rest of the theme
LIVE_RED    <- "#e63946"
LIVE_AMBER  <- "#f4a261"
LIVE_YELLOW <- "#f9c74f"
LIVE_GREEN  <- "#2dc653"
LIVE_CYAN   <- "#48cae4"

# PAGASA hourly rainfall color code for a peak intensity in mm/h
rain_advisory <- function(peak_mmh) {
  if (is.null(peak_mmh) || is.na(peak_mmh)) {
    list(lbl = "UNAVAILABLE", col = "#4a5a6a")
  } else if (peak_mmh >= 30) {
    list(lbl = "RED — TORRENTIAL", col = LIVE_RED)
  } else if (peak_mmh >= 15) {
    list(lbl = "ORANGE — INTENSE", col = LIVE_AMBER)
  } else if (peak_mmh >= 7.5) {
    list(lbl = "YELLOW — HEAVY", col = LIVE_YELLOW)
  } else {
    list(lbl = "NONE — NO WARNING", col = LIVE_GREEN)
  }
}

quake_color <- function(mag) {
  ifelse(mag >= 6, LIVE_RED, ifelse(mag >= 4.5, LIVE_AMBER, LIVE_CYAN))
}

ssa_color <- function(ssa) c(LIVE_GREEN, LIVE_YELLOW, LIVE_AMBER, LIVE_RED)[ssa]

live_metric <- function(label, value) {
  div(class = "live-metric",
    div(class = "live-metric-label", label),
    div(class = "live-metric-value", value)
  )
}

live_panel_head <- function(title) {
  div(class = "live-panel-head",
    span(class = "chart-sub-label", style = "margin-bottom:0;", title),
    span(class = "live-tag", span(class = "live-dot"), "LIVE")
  )
}

live_offline_panel <- function(title, source) {
  div(class = "live-panel",
    div(class = "live-panel-head",
      span(class = "chart-sub-label", style = "margin-bottom:0;", title)
    ),
    div(class = "live-offline-msg",
      paste0(source, " feed unreachable — retrying automatically."))
  )
}

# ── Tab layout ───────────────────────────────────────────────
live_monitor_ui <- function() {
  tagList(
    div(class = "section-label", "LIVE MONITOR — REAL-TIME FEEDS"),
    div(class = "live-feed-bar",
      uiOutput("live_feed_status", inline = TRUE),
      actionButton("refresh_live", "REFRESH", class = "live-refresh-btn")
    ),
    fluidRow(
      column(5, uiOutput("live_weather_panel")),
      column(7,
        div(class = "risk-chart-card",
          div(class = "chart-sub-label", "Hourly Rainfall — Next 24 Hours (Open-Meteo)"),
          plotlyOutput("live_rain_chart", height = "292px")
        )
      )
    ),
    fluidRow(
      column(5, uiOutput("live_surge_panel")),
      column(7,
        div(class = "risk-chart-card", style = "padding-bottom:16px;",
          div(class = "chart-sub-label",
              "Earthquakes — Philippine Region, Last 24 Hours (USGS)"),
          uiOutput("live_quake_list")
        )
      )
    )
  )
}

# ── Outputs (called once from server.R) ──────────────────────
live_monitor_outputs <- function(output, live_wx_rv, live_eq_rv,
                                 live_surge_rv, live_status_rv) {

  output$live_feed_status <- renderUI({
    st <- live_status_rv()
    if (is.null(st)) {
      return(span(class = "live-feed-text live-feed-off", "CONNECTING TO LIVE FEEDS…"))
    }
    srcs <- c(
      if (st$weather_ok)       "OPEN-METEO" else NULL,
      if (st$quakes_ok)        "USGS"       else NULL,
      if (isTRUE(st$surge_ok)) "MARINE"     else NULL
    )
    if (length(srcs) == 0) {
      span(class = "live-feed-text live-feed-off",
        paste0("LIVE FEEDS UNREACHABLE (LAST TRY ", format(st$at, "%H:%M:%S"), ")"))
    } else {
      span(class = "live-feed-text",
        span(class = "live-dot"),
        paste0("LIVE — ", paste(srcs, collapse = " + "),
               " · UPDATED ", format(st$at, "%H:%M:%S")))
    }
  })

  # Current weather card with metric grid + PAGASA rainfall advisory pill
  output$live_weather_panel <- renderUI({
    wx <- live_wx_rv()
    if (is.null(wx)) {
      return(live_offline_panel("CURRENT WEATHER — QUEZON CITY", "Open-Meteo"))
    }
    adv <- rain_advisory(wx$rain_peak_mmh)
    div(class = "live-panel",
      live_panel_head("CURRENT WEATHER — QUEZON CITY"),
      div(class = "live-hero",
        span(class = "live-hero-temp", paste0(round(wx$temp, 1), "°C")),
        span(class = "live-hero-cond", wx$condition)
      ),
      div(class = "live-metric-grid",
        live_metric("Humidity",  paste0(wx$humidity, "%")),
        live_metric("Wind",      paste0(round(wx$wind, 1), " km/h")),
        live_metric("Rain now",  paste0(wx$precip_now, " mm")),
        live_metric("24h total", paste0(round(wx$rain_total_24h, 1), " mm")),
        live_metric("24h peak",  paste0(round(wx$rain_peak_mmh, 1), " mm/h")),
        live_metric("Rain prob", if (is.na(wx$rain_prob_max)) "—" else paste0(wx$rain_prob_max, "%"))
      ),
      div(class = "live-adv-pill",
        style = paste0("color:", adv$col, ";border-color:", adv$col, ";"),
        paste0("RAINFALL ADVISORY: ", adv$lbl)
      )
    )
  })

  # Hourly rainfall bars, colored by PAGASA intensity thresholds
  output$live_rain_chart <- renderPlotly({
    wx <- live_wx_rv()
    if (is.null(wx) || is.null(wx$rain_series)) {
      return(
        plot_ly() %>%
          layout(
            paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "#0d1427",
            xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
            annotations = list(list(
              text = "OPEN-METEO FEED UNREACHABLE", showarrow = FALSE,
              font = list(color = "#3a4a5c", size = 11,
                          family = "'IBM Plex Mono', monospace")
            ))
          ) %>%
          config(displayModeBar = FALSE)
      )
    }
    rs   <- wx$rain_series
    lbls <- format(as.POSIXct(rs$time, format = "%Y-%m-%dT%H:%M"), "%H:00")
    cols <- ifelse(rs$mm >= 30, LIVE_RED,
            ifelse(rs$mm >= 15, LIVE_AMBER,
            ifelse(rs$mm >= 7.5, LIVE_YELLOW, LIVE_CYAN)))
    plot_ly(
      x = lbls, y = rs$mm, type = "bar",
      marker = list(color = cols, line = list(width = 0)),
      hovertemplate = "<b>%{x}</b><br>Rain: %{y} mm<extra></extra>"
    ) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "#0d1427",
        font  = list(family = "'IBM Plex Mono', monospace", color = "#6a7a8a", size = 11),
        xaxis = list(
          gridcolor = "#1a2540", zerolinecolor = "#1a2540",
          tickfont = list(color = "#5a6a7a", size = 9),
          title = "", categoryorder = "array", categoryarray = lbls
        ),
        yaxis = list(
          gridcolor = "#1a2540", zerolinecolor = "#1a2540",
          rangemode = "tozero",
          title = list(text = "mm / hour", font = list(color = "#3a4a5c", size = 10)),
          tickfont = list(color = "#5a6a7a", size = 10)
        ),
        bargap = 0.3, showlegend = FALSE,
        margin = list(l = 50, r = 10, t = 10, b = 40)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # Coastal wave conditions → approximate SSA proxy badge
  output$live_surge_panel <- renderUI({
    sg <- live_surge_rv()
    if (is.null(sg)) {
      return(live_offline_panel("COASTAL CONDITIONS — QUEZON PROVINCE", "Open-Meteo Marine"))
    }
    ssa_lbls <- c("SSA1 (<1 m)", "SSA2 (1–2 m)", "SSA3 (2–4 m)", "SSA4 (>4 m)")
    col <- ssa_color(sg$ssa_active)
    div(class = "live-panel",
      live_panel_head("COASTAL CONDITIONS — QUEZON PROVINCE"),
      div(class = "live-hero",
        span(class = "live-hero-temp", paste0(round(sg$wave_now, 1), " m")),
        span(class = "live-hero-cond", "significant wave height")
      ),
      div(class = "live-metric-grid",
        live_metric("24h peak",  paste0(round(sg$wave_peak, 1), " m")),
        live_metric("Wind wave", if (is.null(sg$wind_wave) || is.na(sg$wind_wave)) "—"
                                 else paste0(round(sg$wind_wave, 1), " m")),
        live_metric("SSA proxy", ssa_lbls[sg$ssa_active])
      ),
      div(class = "live-adv-pill",
        style = paste0("color:", col, ";border-color:", col, ";"),
        paste0("SURGE PROXY LEVEL: ", ssa_lbls[sg$ssa_active])
      ),
      div(class = "live-panel-note",
        "Wave-height proxy from Open-Meteo Marine — consult PAGASA for official SSA advisories.")
    )
  })

  # Quake list: strongest first, magnitude badge colored by severity
  output$live_quake_list <- renderUI({
    eq <- live_eq_rv()
    if (is.null(eq)) {
      return(div(class = "live-offline-msg",
        "USGS feed unreachable — retrying automatically."))
    }
    if (nrow(eq) == 0) {
      return(div(class = "live-offline-msg",
        "No M2.5+ earthquakes recorded in the Philippine region in the last 24 hours."))
    }
    rows <- lapply(seq_len(nrow(eq)), function(i) {
      q <- eq[i, ]
      dist_qc <- round(geo_distance_km(QC_LAT, QC_LON, q$lat, q$lon))
      div(class = "live-quake-row",
        span(class = "live-quake-mag",
          style = paste0("color:", quake_color(q$mag), ";border-color:", quake_color(q$mag), ";"),
          paste0("M ", format(q$mag, nsmall = 1))
        ),
        div(class = "live-quake-body",
          div(class = "live-quake-place", q$place),
          div(class = "live-quake-meta",
            paste0(format(q$time, "%b %d, %H:%M"), " PHT · depth ", round(q$depth),
                   " km · ", format(dist_qc, big.mark = ","), " km from QC"))
        )
      )
    })
    do.call(tagList, rows)
  })
}
