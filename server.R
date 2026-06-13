# Shared dark Carto basemap used by every leaflet map
add_dark_tiles <- function(map) {
  addTiles(map,
    urlTemplate = "https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png",
    attribution = "© OpenStreetMap © CARTO",
    options = tileOptions(subdomains = "abcd", maxZoom = 19)
  )
}

# Origin pin + dashed line for an evacuation route; shared between the
# leafletProxy observer and the evac_map rebuild on tab re-entry
add_route_layers <- function(map, route) {
  map %>%
    addCircleMarkers(
      lng = route$origin_lon, lat = route$origin_lat, radius = 8,
      color = "#48cae4", fillColor = "#48cae4",
      fillOpacity = 0.9, weight = 2,
      label = if (identical(route$source, "geo")) "YOU ARE HERE"
              else paste0("FROM: ", route$origin),
      group = "Route"
    ) %>%
    addPolylines(
      lng = c(route$origin_lon, route$dest_lon),
      lat = c(route$origin_lat, route$dest_lat),
      color = "#48cae4", weight = 3, opacity = 0.9, dashArray = "8,6",
      label = paste0(route$origin, " → ", route$dest, " (", route$time, " min)"),
      group = "Route"
    )
}

add_pop_density <- function(map, group = "Population Density", fill_opacity = 0.38,
                            opacity = 0.7, include_popups = TRUE) {
  if (length(pop_lat) == 0 || length(pop_lat) != length(pop_lon)) return(map)

  popups <- if (include_popups) {
    popup_html(paste0(
      "<b style='color:#f9c74f;'>",
      format(pop_total, big.mark = ","),
      " residents</b>"
    ))
  } else {
    NULL
  }

  addCircleMarkers(
    map,
    lng = pop_lon, lat = pop_lat, radius = pop_rad,
    color = "#f9c74f", fillColor = "#f9c74f",
    fillOpacity = fill_opacity, weight = 1, opacity = opacity,
    popup = popups,
    group = group
  )
}

server <- function(input, output, session) {

  emergency_state <- reactiveVal(FALSE)
  acked_alerts <- reactiveVal(character(0))

  emergency_alert <- reactive({
    list(
      id = "emergency_declared",
      sev = "CRITICAL",
      title = "Citywide Emergency Protocols Active",
      desc = paste0(
        "Emergency command has declared active response protocols for all high-risk zones. ",
        "Flood monitoring, evacuation coordination, and field dispatch are now in emergency mode."
      ),
      area = "Quezon City - All High-Risk Zones",
      time = paste0("Today, ", format(Sys.time(), "%H:%M"))
    )
  })

  # ---- Live feeds (Open-Meteo weather + marine + USGS earthquakes) ----
  # Live data renders on its own Live Monitor tab (live_monitor.R); the
  # Alerts tab carries only the dataset-derived alert cards.
  live_status_rv <- reactiveVal(NULL)
  live_wx_rv     <- reactiveVal(NULL)   # current weather for QC (flood risk)
  live_eq_rv     <- reactiveVal(NULL)   # PH-region quakes, last 24 h
  live_surge_rv  <- reactiveVal(NULL)   # current marine data (storm surge proxy)
  live_prev_rv   <- reactiveVal(NULL)   # last snapshot, for change-detection notices

  refresh_live_feeds <- function() {
    wx <- fetch_live_weather()
    eq <- fetch_live_quakes()
    sg <- fetch_live_surge()

    # Notify on any change from the previous snapshot, however minor.
    notices <- live_change_notices(live_prev_rv(), wx, eq, sg)
    for (n in notices) {
      showNotification(n$msg, type = n$type, duration = 7)
    }
    live_prev_rv(list(wx = wx, quakes = eq, surge = sg))

    live_wx_rv(wx)
    live_eq_rv(eq)
    live_surge_rv(sg)
    live_status_rv(list(
      at         = Sys.time(),
      weather_ok = !is.null(wx),
      quakes_ok  = !is.null(eq),
      surge_ok   = !is.null(sg)
    ))
  }

  observe({
    invalidateLater(LIVE_REFRESH_MS, session)
    refresh_live_feeds()
  })

  observeEvent(input$refresh_live, refresh_live_feeds())

  live_monitor_outputs(output, live_wx_rv, live_eq_rv, live_surge_rv, live_status_rv)

  output$live_nav_health <- renderUI({
    st <- live_status_rv()
    if (is.null(st)) {
      return(tags$span(
        class = "live-nav-health live-nav-health-waiting",
        tags$span(class = "live-nav-health-dot"),
        tags$span("CONNECTING")
      ))
    }

    srcs <- c(if (st$weather_ok) "WX" else NULL, if (st$quakes_ok) "QUAKE" else NULL)
    if (length(srcs) == 0) {
      tags$span(
        class = "live-nav-health live-nav-health-down",
        tags$span(class = "live-nav-health-dot"),
        tags$span("OFFLINE"),
        tags$span(class = "live-nav-health-time", format(st$at, "%H:%M:%S"))
      )
    } else {
      tags$span(
        class = "live-nav-health",
        tags$span(class = "live-nav-health-dot"),
        tags$span(paste(srcs, collapse = " + ")),
        tags$span(class = "live-nav-health-time", format(st$at, "%H:%M:%S"))
      )
    }
  })

  # Base alerts: live-derived when feeds are available, static fallback when offline.
  base_alerts <- reactive({
    live <- generate_alerts_from_live(live_wx_rv(), live_eq_rv(), live_surge_rv())
    if (!is.null(live)) {
      lapply(seq_along(live), function(i) {
        a <- live[[i]]
        a$id <- paste0("live_", i, "_", a$id)
        a
      })
    } else {
      lapply(seq_along(alerts), function(i) {
        a <- alerts[[i]]
        a$id <- paste0("base_", i)
        a
      })
    }
  })

  current_alerts <- reactive({
    if (emergency_state()) c(list(emergency_alert()), base_alerts()) else base_alerts()
  })

  alert_counts <- reactive({
    sevs <- vapply(current_alerts(), function(alert) alert$sev, character(1))
    c(
      ALL = length(sevs),
      CRITICAL = sum(sevs == "CRITICAL"),
      WARNING = sum(sevs == "WARNING"),
      INFO = sum(sevs == "INFO")
    )
  })

  unacked_alert_count <- reactive({
    ids <- vapply(current_alerts(), function(alert) alert$id, character(1))
    length(setdiff(ids, acked_alerts()))
  })

  output$alerts_menu <- renderMenu({
    count <- unacked_alert_count()
    menuItem(
      "Alerts",
      tabName = "alerts",
      icon = icon("bell"),
      badgeLabel = if (count > 0) count else NULL,
      badgeColor = if (emergency_state()) "red" else "yellow"
    )
  })

  output$system_status <- renderUI({
    if (emergency_state()) {
      tags$span(
        class = "status-system status-system-critical",
        tags$span(class = "status-dot status-dot-critical"),
        tags$span(class = "status-critical", "EMERGENCY ACTIVE")
      )
    } else {
      tags$span(
        class = "status-system",
        tags$span(class = "status-dot"),
        tags$span(class = "status-ok", "SYSTEM OPERATIONAL")
      )
    }
  })

  # ---- Overview KPIs ----
  output$overview_kpis <- renderUI({
    fluidRow(
      column(3, div(class = "kpi-card kpi-red",
        div(class = "kpi-label", "Active Flood Warnings"),
        div(class = "kpi-number", active_warnings),
        div(class = "kpi-sublabel", paste0("↑ +", warn_delta, " moderate zones")),
        div(class = "kpi-bg-icon", "⚠")
      )),
      column(3, div(class = "kpi-card kpi-amber",
        div(class = "kpi-label", "Affected Barangays"),
        div(class = "kpi-number", affected_barangays),
        div(class = "kpi-sublabel", "across Quezon City"),
        div(class = "kpi-bg-icon", "🏘")
      )),
      column(3, div(class = "kpi-card kpi-green",
        div(class = "kpi-label", "Evacuation Centers Open"),
        div(class = "kpi-number", evac_centers),
        div(class = "kpi-sublabel", paste0(evac_capacity, "% capacity available")),
        div(class = "kpi-bg-icon", "⛺")
      )),
      column(3, div(class = "kpi-card kpi-cyan",
        div(class = "kpi-label", "Population at Risk"),
        div(class = "kpi-number", pop_at_risk),
        div(class = "kpi-sublabel", "children & seniors"),
        div(class = "kpi-bg-icon", "👥")
      ))
    )
  })

  # ---- City risk gauge (live-adjusted) ----
  output$city_risk_gauge <- renderUI({
    wx    <- live_wx_rv()
    scores <- live_flood_scores(wx, risk_scores)
    risk   <- round(mean(scores))
    col    <- if (risk >= 70) "#e63946" else if (risk >= 40) "#f4a261" else "#2dc653"
    lbl    <- if (risk >= 70) "HIGH RISK" else if (risk >= 40) "MODERATE RISK" else "LOW RISK"
    rain_line <- if (!is.null(wx)) paste0(
      '<div style="font-family:IBM Plex Mono,monospace;font-size:9px;color:#3a4a5c;margin-top:4px;">',
      '☔ ', round(wx$rain_peak_mmh, 1), ' mm/h peak · ', wx$condition, '</div>'
    ) else ""
    HTML(paste0(
      '<div style="background:#111827;border:1px solid #192233;border-radius:8px;',
      'padding:24px 20px 18px;text-align:center;margin-bottom:16px;">',
      '<div style="font-family:Syne,sans-serif;font-size:9px;font-weight:700;',
      'letter-spacing:4px;color:#3a4a5c;text-transform:uppercase;margin-bottom:16px;">',
      'OVERALL CITY RISK SCORE</div>',
      '<svg viewBox="0 0 200 115" width="200" height="115"',
      ' style="display:block;margin:0 auto;overflow:visible;">',
      '<path d="M 20,100 A 80,80 0 0,1 180,100" fill="none" stroke="#1a2540"',
      ' stroke-width="16" stroke-linecap="round"/>',
      '<path d="M 20,100 A 80,80 0 0,1 180,100" fill="none" stroke="', col, '"',
      ' stroke-width="16" stroke-linecap="round" pathLength="100"',
      ' stroke-dasharray="', risk, ' 100"',
      ' style="filter:drop-shadow(0 0 6px ', col, ');"/>',
      '<text x="100" y="88" text-anchor="middle"',
      ' font-family="IBM Plex Mono,monospace" font-size="36" font-weight="700"',
      ' fill="', col, '">', risk, '</text>',
      '<text x="100" y="108" text-anchor="middle"',
      ' font-family="IBM Plex Mono,monospace" font-size="10" fill="#3a4a5c">/ 100</text>',
      '</svg>',
      '<div style="font-family:Syne,sans-serif;font-size:10px;font-weight:700;',
      'letter-spacing:3px;color:', col, ';margin-top:6px;">', lbl, '</div>',
      rain_line,
      '</div>'
    ))
  })

  # ---- Priority barangays (composite risk index) ----
  output$priority_table <- DT::renderDT({
    DT::datatable(
      priority_df,
      rownames  = FALSE,
      selection = "single",
      class     = "stripe",
      options   = list(
        pageLength = 12,
        dom        = "t",
        ordering   = FALSE,
        scrollX    = TRUE,
        autoWidth  = FALSE,
        columnDefs = list(
          list(width = "55px",  targets = 0, className = "dt-center"),
          list(width = "150px", targets = 1),
          list(width = "100px", targets = 2, className = "dt-center"),
          list(width = "110px", targets = 3, className = "dt-center"),
          list(width = "120px", targets = 4, className = "dt-center"),
          list(width = "120px", targets = 5, className = "dt-center")
        )
      )
    ) %>%
      DT::formatStyle(
        c("Rank", "Barangay", "Population", "Vulnerability", "Flood Proximity"),
        color = "#8899aa"
      ) %>%
      DT::formatStyle(
        "Composite Risk",
        target          = "row",
        backgroundColor = styleInterval(
          c(40, 70),
          c("rgba(45,198,83,0.07)", "rgba(244,162,97,0.10)", "rgba(230,57,70,0.12)")
        )
      ) %>%
      DT::formatStyle("Composite Risk",
        color      = styleInterval(c(40, 70), c("#2dc653", "#f4a261", "#e63946")),
        fontWeight = "bold"
      )
  }, server = FALSE)

  observeEvent(input$priority_table_rows_selected, {
    row <- input$priority_table_rows_selected
    if (length(row) != 1) return()
    barangay <- priority_df$Barangay[row]
    updateSelectInput(session, "flood_search", selected = barangay)
    updateSelectInput(session, "district_filter", selected = "")
    updateSelectInput(session, "risk_filter", selected = "All")
    updateTabItems(session, "active_tab", "flood")
  }, ignoreInit = TRUE)

  # ---- Heatmap ----
  # Re-render whenever the heatmap tab is opened: if the widget data arrives
  # while the tab pane is hidden (rapid tab switching), the browser drops it
  # and the map stays an empty gray canvas. Tab-gating re-sends it on entry.
  output$metro_map <- renderLeaflet({
    req(input$active_tab == "heatmap")
    m <- leaflet() %>%
      fitBounds(lng1 = 120.975, lat1 = 14.595, lng2 = 121.120, lat2 = 14.780) %>%
      add_dark_tiles() %>%
      addRectangles(
        lng1 = flood_raw$bbox_minlon, lat1 = flood_raw$bbox_minlat,
        lng2 = flood_raw$bbox_maxlon, lat2 = flood_raw$bbox_maxlat,
        color = hmap_col, fillColor = hmap_col,
        fillOpacity = 0.10, weight = 2, opacity = 0.85,
        popup = popup_html(paste0(
          "<b style='color:#48cae4;'>", hmap_names, "</b><br>",
          "Risk Score: <b style='color:", hmap_col, ";'>", round(hmap_risk, 1), "</b>"
        )),
        group = "Flood Risk"
      ) %>%
      addCircleMarkers(
        lng = eq_lon, lat = eq_lat, radius = eq_mag * 1.8,
        color = "#9b59b6", fillColor = "#9b59b6",
        fillOpacity = 0.5, weight = 2, opacity = 0.85,
        popup = popup_html(paste0(
          "<b style='color:#9b59b6;'>Magnitude ", eq_mag, "</b><br>",
          "Date/Time: <b>", eq_datetime, "</b><br>",
          "Depth: <b>", eq_depth_label, "</b>"
        )),
        group = "Earthquake Zones"
      ) %>%
      addRectangles(
        lng1 = land_raw$bbox_minlon, lat1 = land_raw$bbox_minlat,
        lng2 = land_raw$bbox_maxlon, lat2 = land_raw$bbox_maxlat,
        color = land_col, fillColor = land_col,
        fillOpacity = 0.10, weight = 2, opacity = 0.85,
        popup = popup_html(paste0(
          "<b style='color:", land_col, ";'>Landslide — ",
          land_raw$hazard_description, " Hazard</b><br>",
          "Hazard Class: <b>", land_raw$hazard_class, " / 3</b>"
        )),
        group = "Landslide"
      ) %>%
      add_pop_density() %>%
      addRectangles(
        lng1 = surge_raw$bbox_minlon, lat1 = surge_raw$bbox_minlat,
        lng2 = surge_raw$bbox_maxlon, lat2 = surge_raw$bbox_maxlat,
        color = surge_col, fillColor = surge_col,
        fillOpacity = 0.10, weight = 2, opacity = 0.85,
        popup = popup_html(paste0(
          "<b style='color:", surge_col, ";'>", surge_raw$storm_surge_advisory,
          " — ", surge_raw$hazard_level, " Hazard</b><br>",
          "Surge Height: <b>", surge_raw$surge_height_category, "</b><br>",
          surge_raw$hazard_description, "<br>",
          "Risk Score: <b style='color:", surge_col, ";'>", surge_raw$surge_risk_score, "</b>"
        )),
        group = "Storm Surge"
      ) %>%
      addControl(html = info_html,   position = "topright") %>%
      addControl(html = legend_html, position = "bottomright")
    # Hide whichever layers are currently toggled off, so a re-render
    # preserves the user's selections (isolate: toggles use leafletProxy)
    shown <- isolate(reactiveValuesToList(layer_shown))
    all_groups <- c(heatmap_layers, toggle_surge = "Storm Surge")
    for (id in names(all_groups)) {
      if (!isTRUE(shown[[id]])) m <- hideGroup(m, all_groups[[id]])
    }
    m
  })

  # ---- Heatmap layer toggles ----
  layer_shown <- reactiveValues(
    toggle_flood = TRUE, toggle_quake = FALSE, toggle_land = FALSE,
    toggle_pop = FALSE, toggle_surge = FALSE
  )
  last_toggled_layer <- reactiveVal("toggle_flood")
  heatmap_layers <- c(
    toggle_flood = "Flood Risk",
    toggle_quake = "Earthquake Zones",
    toggle_land  = "Landslide",
    toggle_pop   = "Population Density"
  )

  for (btn_id in names(heatmap_layers)) {
    local({
      id    <- btn_id
      group <- heatmap_layers[[id]]
      observeEvent(input[[id]], {
        layer_shown[[id]] <- !layer_shown[[id]]
        last_toggled_layer(id)
        if (layer_shown[[id]]) {
          leafletProxy("metro_map") %>% showGroup(group)
          shinyjs::addClass(id = id, class = "pill-active")
        } else {
          leafletProxy("metro_map") %>% hideGroup(group)
          shinyjs::removeClass(id = id, class = "pill-active")
        }
      })
    })
  }

  # Storm surge zones lie on the Quezon Province coast, outside the Metro
  # Manila view — fly there when shown, return when hidden.
  observeEvent(input$toggle_surge, {
    layer_shown$toggle_surge <- !layer_shown$toggle_surge
    last_toggled_layer("toggle_surge")
    if (layer_shown$toggle_surge) {
      leafletProxy("metro_map") %>%
        showGroup("Storm Surge") %>%
        flyToBounds(lng1 = 120.760, lat1 = 14.370, lng2 = 120.940, lat2 = 14.500)
      shinyjs::addClass(id = "toggle_surge", class = "pill-active")
    } else {
      leafletProxy("metro_map") %>%
        hideGroup("Storm Surge") %>%
        flyToBounds(lng1 = 120.975, lat1 = 14.595, lng2 = 121.120, lat2 = 14.780)
      shinyjs::removeClass(id = "toggle_surge", class = "pill-active")
    }
  })

  # ---- Heatmap layer info panel ----
  layer_descriptions <- list(
    toggle_flood = list(
      icon  = "&#x1F4A7;",
      title = "Flood Risk Zones",
      color = "#48cae4",
      body  = paste0(
        "Areas are shaded by flood risk score derived from Project NOAH hazard data. ",
        "<strong>Red</strong> zones (score &ge;70) face critical inundation &mdash; depths exceed 1.5&nbsp;m in a ",
        "100-year return-period event. <strong>Orange</strong> zones are moderate (0.5&ndash;1.5&nbsp;m). ",
        "<strong>Green</strong> zones are low-risk (0.1&ndash;0.5&nbsp;m). ",
        "The southernmost corridor of Quezon City along the Cubao&ndash;San&nbsp;Francisco&nbsp;del&nbsp;Monte ",
        "lowlands carries the highest exposure due to poor drainage and proximity to Marikina watershed runoff."
      )
    ),
    toggle_quake = list(
      icon  = "&#x26A1;",
      title = "Earthquake Epicentre Zones",
      color = "#9b59b6",
      body  = paste0(
        "Purple circles mark PHIVOLCS-recorded earthquake epicentres near Quezon City. ",
        "Circle <strong>size scales with magnitude</strong> &mdash; larger circles represent stronger events. ",
        "The <strong>West Valley Fault</strong> runs along the eastern edge of Metro Manila and ",
        "is capable of generating a magnitude 7.2 event, placing barangays such as ",
        "Batasan Hills, Commonwealth, and Fairview in the primary rupture corridor. ",
        "Shallow-focus quakes (&lt;20&nbsp;km depth) amplify ground shaking and structural damage risk."
      )
    ),
    toggle_land = list(
      icon  = "&#x26F0;",
      title = "Landslide Hazard Zones",
      color = "#f4a261",
      body  = paste0(
        "Zones are classified by MGB-DENR landslide susceptibility. ",
        "<strong>Red</strong> (High) areas have steep slopes, unstable soils, and a history of mass movement &mdash; ",
        "evacuation is recommended during Rainfall Warning Level 2 or higher. ",
        "<strong>Orange</strong> (Medium) zones require close monitoring during prolonged rain. ",
        "<strong>Green</strong> (Low) areas have minor slope instability. ",
        "Northern and eastern QC highlands (Novaliches, Payatas, Batasan) ",
        "concentrate the highest landslide risk due to volcanic tuff and clay-rich soils."
      )
    ),
    toggle_pop = list(
      icon  = "&#x1F465;",
      title = "Population Density &amp; Vulnerability",
      color = "#f9c74f",
      body  = paste0(
        "Yellow circles represent the most vulnerable barangays ranked by a composite score ",
        "blending <strong>total population</strong>, proportion of <strong>children under 5</strong>, ",
        "and <strong>seniors 65+</strong> (census data, PSA 2020). Larger circles = larger population. ",
        "High-scoring barangays like Apolonio Samson, Batasan Hills, and Commonwealth ",
        "require priority resource pre-positioning because dependent populations have ",
        "limited mobility during rapid-onset disasters. This layer guides evacuation planning."
      )
    ),
    toggle_surge = list(
      icon  = "&#x1F30A;",
      title = "Storm Surge Hazard Zones",
      color = "#e63946",
      body  = paste0(
        "Zones along <strong>Manila Bay</strong> show PAGASA storm surge advisory areas (SSA1&ndash;SSA4). ",
        "SSA4 (surge &gt;4&nbsp;m) carries the highest coastal inundation risk for low-lying ",
        "communities in Malabon, Navotas, and the Manila bayside corridor within 30&nbsp;km of QC. ",
        "<strong>Red</strong> zones face depth &gt;1.5&nbsp;m; <strong>Orange</strong> 0.5&ndash;1.5&nbsp;m; ",
        "<strong>Green</strong> 0.2&ndash;0.5&nbsp;m. Typhoons making landfall south of Manila Bay ",
        "push the highest surges into these zones. QC residents in ground-floor housing ",
        "near flood-linked drainage outfalls are also indirectly at risk."
      )
    )
  )

  output$layer_info_panel <- renderUI({
    id <- last_toggled_layer()
    d  <- layer_descriptions[[id]]
    if (is.null(d)) return(NULL)

    is_on <- isTRUE(layer_shown[[id]])
    status_label <- if (is_on) "LAYER ON — WHY IS THIS HIGHLIGHTED?" else "LAYER OFF"
    status_color <- if (is_on) "#607d8b" else "#455a64"

    div(
      style = paste0(
        "margin-top:14px;padding:14px 16px;",
        "background:#0d1b2a;border:1px solid rgba(255,255,255,0.08);",
        "border-radius:8px;"
      ),
      div(style = paste0("font-size:11px;letter-spacing:1px;color:", status_color, ";margin-bottom:10px;"),
          status_label),
      div(
        style = paste0(
          "border-left:3px solid ", d$color, ";",
          "background:rgba(255,255,255,0.04);",
          "border-radius:6px;padding:12px 16px;"
        ),
        div(
          style = "display:flex;align-items:center;gap:8px;margin-bottom:8px;",
          HTML(paste0('<span style="font-size:18px;">', d$icon, '</span>')),
          tags$strong(style = paste0("color:", d$color, ";font-size:14px;letter-spacing:.5px;"),
                      HTML(d$title))
        ),
        p(style = "margin:0;font-size:12.5px;color:#b0bec5;line-height:1.6;",
          HTML(d$body))
      )
    )
  })

  # ---- Flood monitor table ----
  # Bidirectional cascading: district narrows barangay list; barangay auto-sets district.
  observeEvent(input$district_filter, {
    dist <- input$district_filter
    if (!is.null(dist) && nchar(trimws(dist)) > 0) {
      bgys <- sort(unique(flood_df$Barangay[flood_df$District == dist]))
      updateSelectInput(session, "flood_search",
                        choices  = c("All Barangays" = "", bgys),
                        selected = "")
    } else {
      updateSelectInput(session, "flood_search",
                        choices  = c("All Barangays" = "", sort(unique(flood_df$Barangay))),
                        selected = "")
    }
  }, ignoreInit = TRUE)

  observeEvent(input$flood_search, {
    bgy <- input$flood_search
    if (!is.null(bgy) && nchar(trimws(bgy)) > 0) {
      dist <- flood_df$District[flood_df$Barangay == bgy][1]
      updateSelectInput(session, "district_filter", selected = dist)
    }
  }, ignoreInit = TRUE)

  # Barangay detail card — shows live row from flood_df when a barangay is selected.
  output$flood_bgy_detail <- renderUI({
    bgy <- input$flood_search
    if (is.null(bgy) || nchar(trimws(bgy)) == 0) return(NULL)
    row <- flood_df[flood_df$Barangay == bgy, , drop = FALSE]
    if (nrow(row) == 0) return(NULL)
    wl   <- row[["Water Level (m)"]]
    risk <- row[["Risk Level"]]
    trend <- row[["Trend"]]
    stat  <- row[["Status"]]
    col  <- if (risk == "Critical") "#e63946" else if (risk == "Warning") "#f4a261" else "#2dc653"
    div(class = "risk-chart-card",
      style = paste0("border-left: 3px solid ", col, "; margin-bottom: 16px;"),
      div(style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:16px;",
        div(
          div(style = "font-family:'IBM Plex Mono',monospace; font-size:10px; letter-spacing:2px; color:#3a4a5c; margin-bottom:4px;",
              "SELECTED BARANGAY"),
          div(style = "font-family:'IBM Plex Mono',monospace; font-size:18px; font-weight:700; color:#e0e8f0;",
              bgy)
        ),
        div(style = "display:flex; gap:24px; flex-wrap:wrap;",
          div(style = "text-align:center;",
            div(style = paste0("font-family:'IBM Plex Mono',monospace; font-size:28px; font-weight:700; color:", col, ";"),
                paste0(wl, " m")),
            div(style = "font-family:'IBM Plex Mono',monospace; font-size:9px; letter-spacing:2px; color:#3a4a5c;",
                "WATER LEVEL")
          ),
          div(style = "text-align:center;",
            div(style = paste0("font-family:'IBM Plex Mono',monospace; font-size:18px; font-weight:700; color:", col, ";"),
                risk),
            div(style = "font-family:'IBM Plex Mono',monospace; font-size:9px; letter-spacing:2px; color:#3a4a5c;",
                "RISK LEVEL")
          ),
          div(style = "text-align:center;",
            div(style = "font-family:'IBM Plex Mono',monospace; font-size:18px; font-weight:700; color:#48cae4;",
                trend),
            div(style = "font-family:'IBM Plex Mono',monospace; font-size:9px; letter-spacing:2px; color:#3a4a5c;",
                "TREND")
          ),
          div(style = "text-align:center;",
            div(style = paste0("font-family:'IBM Plex Mono',monospace; font-size:18px; font-weight:700; color:", col, ";"),
                stat),
            div(style = "font-family:'IBM Plex Mono',monospace; font-size:9px; letter-spacing:2px; color:#3a4a5c;",
                "STATUS")
          )
        )
      )
    )
  })

  flood_filtered <- reactive({
    df <- flood_df
    if (!is.null(input$risk_filter) && input$risk_filter != "All") {
      df <- df[df[["Risk Level"]] == input$risk_filter, , drop = FALSE]
    }
    if (!is.null(input$district_filter) && nchar(trimws(input$district_filter)) > 0) {
      df <- df[df$District == input$district_filter, , drop = FALSE]
    }
    if (!is.null(input$flood_search) && nchar(trimws(input$flood_search)) > 0) {
      df <- df[df$Barangay == input$flood_search, , drop = FALSE]
    }
    df
  })

  observeEvent(input$clear_flood_filters, {
    updateSelectInput(session, "flood_search",
                      choices  = c("All Barangays" = "", sort(unique(flood_df$Barangay))),
                      selected = "")
    updateSelectInput(session, "district_filter", selected = "")
    updateSelectInput(session, "risk_filter", selected = "All")
  }, ignoreInit = TRUE)

  output$flood_table <- DT::renderDT({
    DT::datatable(
      flood_filtered(),
      rownames  = FALSE,
      selection = "none",
      class     = "stripe",
      options   = list(
        pageLength = 10,
        dom        = "tip",
        scrollX    = TRUE,
        autoWidth  = FALSE,
        columnDefs = list(
          list(width = "130px", targets = 0),
          list(width = "110px", targets = 1),
          list(width = "120px", targets = 2, className = "dt-center"),
          list(width = "100px", targets = 3, className = "dt-center"),
          list(width = "110px", targets = 4, className = "dt-center"),
          list(width = "90px",  targets = 5, className = "dt-center"),
          list(width = "100px", targets = 6, className = "dt-center")
        )
      )
    ) %>%
      DT::formatStyle(
        "Risk Level",
        target          = "row",
        backgroundColor = styleEqual(
          c("Critical", "Warning", "Normal"),
          c("rgba(230,57,70,0.12)", "rgba(244,162,97,0.10)", "rgba(45,198,83,0.07)")
        )
      ) %>%
      DT::formatStyle("Risk Level",
        color      = styleEqual(c("Critical","Warning","Normal"), c("#e63946","#f4a261","#2dc653")),
        fontWeight = "bold"
      ) %>%
      DT::formatStyle("Status",
        color      = styleEqual(c("EVACUATE","ALERT","CLEAR"), c("#e63946","#f4a261","#2dc653")),
        fontWeight = "bold"
      ) %>%
      DT::formatStyle("Water Level (m)",
        color = "#48cae4", fontWeight = "bold"
      ) %>%
      DT::formatStyle("Trend",
        color = styleEqual(
          c("↑ Rising", "↓ Falling", "→ Stable"),
          c("#e63946", "#2dc653", "#f4a261")
        )
      )
  }, server = FALSE)

  # ---- Alerts filter ----
  alert_filter <- reactiveVal("ALL")
  filter_btns  <- c("af_all", "af_critical", "af_warning", "af_info")
  filter_vals  <- c("ALL", "CRITICAL", "WARNING", "INFO")

  for (i in seq_along(filter_btns)) {
    local({
      btn <- filter_btns[i]
      val <- filter_vals[i]
      observeEvent(input[[btn]], {
        alert_filter(val)
        for (b in filter_btns) shinyjs::removeClass(id = b, class = "active-filter")
        shinyjs::addClass(id = btn, class = "active-filter")
      }, ignoreInit = TRUE)
    })
  }

  observe({
    counts <- alert_counts()
    updateActionButton(session, "af_all",      label = paste0("ALL (", counts[["ALL"]], ")"))
    updateActionButton(session, "af_critical", label = paste0("CRITICAL (", counts[["CRITICAL"]], ")"))
    updateActionButton(session, "af_warning",  label = paste0("WARNING (", counts[["WARNING"]], ")"))
    updateActionButton(session, "af_info",     label = paste0("INFO (", counts[["INFO"]], ")"))
  })

  # ---- Alert acknowledgement ----
  # Observe all ack_* inputs generically so this works with dynamic live alert IDs.
  observe({
    ids <- c(vapply(base_alerts(), function(a) a$id, character(1)), "emergency_declared")
    lapply(ids, function(id) {
      btn <- paste0("ack_", id)
      observeEvent(input[[btn]], {
        acked_alerts(union(acked_alerts(), id))
      }, ignoreInit = TRUE, once = FALSE)
    })
  })

  output$alert_cards <- renderUI({
    f <- alert_filter()
    visible_alerts <- current_alerts()
    if (f != "ALL") {
      visible_alerts <- visible_alerts[vapply(visible_alerts, function(alert) alert$sev == f, logical(1))]
    }
    if (length(visible_alerts) == 0) {
      div(style = "text-align:center;padding:60px 0;color:#2e3d50;font-family:'IBM Plex Mono',monospace;font-size:12px;letter-spacing:2px;",
          "NO ALERTS MATCHING SELECTED FILTER")
    } else {
      do.call(tagList, lapply(visible_alerts, function(alert)
        make_alert_card(alert, alert$id, acked = alert$id %in% acked_alerts())))
    }
  })

  # ---- Risk Analysis charts ----
  output$risk_bar <- renderPlotly({
    wx     <- live_wx_rv()
    scores <- live_flood_scores(wx, risk_scores)
    cols   <- risk_color(scores)
    ann    <- if (!is.null(wx)) list(list(
      text      = paste0("☔ Now: ", round(wx$precip_now, 1), " mm/h  |  ",
                         "24h peak: ", round(wx$rain_peak_mmh, 1), " mm/h  |  ",
                         "24h total: ", round(wx$rain_total_24h, 1), " mm  (",
                         wx$condition, ")"),
      x = 0.5, y = 1.08, xref = "paper", yref = "paper", showarrow = FALSE,
      font = list(color = "#48cae4", size = 9, family = "'IBM Plex Mono', monospace")
    )) else list()
    plot_ly(
      x = scenario_lbls, y = scores, type = "bar",
      marker = list(color = cols, line = list(width = 0)),
      hovertemplate = "<b>%{x}</b><br>Risk Score: %{y}<extra></extra>"
    ) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "#0d1427",
        font    = list(family = "'IBM Plex Mono', monospace", color = "#6a7a8a", size = 11),
        xaxis   = list(
          gridcolor     = "#1a2540", zerolinecolor = "#1a2540",
          tickangle     = -30,
          tickfont      = list(color = "#5a6a7a", size = 10),
          title         = "",
          categoryorder = "array",
          categoryarray = scenario_lbls
        ),
        yaxis   = list(
          gridcolor    = "#1a2540", zerolinecolor = "#1a2540",
          range        = c(0, 100),
          title        = list(text = "Risk Score", font = list(color = "#3a4a5c", size = 10)),
          tickfont     = list(color = "#5a6a7a", size = 10)
        ),
        annotations = ann,
        bargap     = 0.35,
        showlegend = FALSE,
        margin     = list(l = 50, r = 10, t = if (length(ann)) 30 else 10, b = 70)
      ) %>%
      config(displayModeBar = FALSE)
  })

  output$river_trend <- renderPlotly({
    plot_ly() %>%
      add_trace(
        x = river_lbl, y = mar_levels, type = "scatter", mode = "lines+markers",
        name = "Marikina River",
        line   = list(color = "#48cae4", width = 2.5),
        marker = list(color = "#48cae4", size = 6),
        hovertemplate = "Marikina: <b>%{y}m</b><extra></extra>"
      ) %>%
      add_trace(
        x = river_lbl, y = pas_levels, type = "scatter", mode = "lines+markers",
        name = "Pasig River",
        line   = list(color = "#f4a261", width = 2.5),
        marker = list(color = "#f4a261", size = 6),
        hovertemplate = "Pasig: <b>%{y}m</b><extra></extra>"
      ) %>%
      add_trace(
        x = river_lbl, y = pam_levels, type = "scatter", mode = "lines+markers",
        name = "Pampanga River",
        line   = list(color = "#e63946", width = 2.5),
        marker = list(color = "#e63946", size = 6),
        hovertemplate = "Pampanga: <b>%{y}m</b><extra></extra>"
      ) %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "#0d1427",
        font   = list(family = "'IBM Plex Mono', monospace", color = "#6a7a8a", size = 11),
        xaxis  = list(
          gridcolor = "#1a2540", zerolinecolor = "#1a2540",
          tickfont  = list(color = "#5a6a7a", size = 10),
          title     = ""
        ),
        yaxis  = list(
          gridcolor = "#1a2540", zerolinecolor = "#1a2540",
          title     = list(text = "Water Level (m)", font = list(color = "#3a4a5c", size = 10)),
          tickfont  = list(color = "#5a6a7a", size = 10)
        ),
        legend = list(
          bgcolor     = "rgba(17,24,39,0.9)",
          bordercolor = "#1e2d4a", borderwidth = 1,
          font        = list(color = "#8899aa", size = 10),
          x = 0.02, y = 0.98
        ),
        margin = list(l = 60, r = 10, t = 10, b = 40)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # ---- Storm surge chart ----
  output$surge_bar <- renderPlotly({
    sg <- live_surge_rv()
    hazard_colors <- c("Low" = "#2dc653", "Medium" = "#f4a261", "High" = "#e63946")
    ssa_lbls <- c("SSA1 (<1m)", "SSA2 (1-2m)", "SSA3 (2-4m)", "SSA4 (>4m)")
    ann <- if (!is.null(sg)) list(list(
      text = paste0("🌊 Live wave: ", round(sg$wave_now, 1), " m  |  ",
                    "24h peak: ", round(sg$wave_peak, 1), " m  |  ",
                    "Active proxy: ", ssa_lbls[sg$ssa_active]),
      x = 0.5, y = 1.08, xref = "paper", yref = "paper", showarrow = FALSE,
      font = list(color = "#48cae4", size = 9, family = "'IBM Plex Mono', monospace")
    )) else list()
    p <- plot_ly()
    for (lvl in names(hazard_colors)) {
      d <- surge_raw[surge_raw$hazard_level == lvl, ]
      # Dim bars for SSA levels below the currently active proxy level
      opacity <- if (!is.null(sg)) {
        ifelse(d$advisory_num <= sg$ssa_active, 1.0, 0.35)
      } else rep(1.0, nrow(d))
      p <- add_trace(p,
        x = d$storm_surge_advisory, y = d$surge_risk_score, type = "bar",
        name = lvl,
        marker = list(
          color   = hazard_colors[[lvl]],
          opacity = opacity,
          line    = list(width = 0)
        ),
        hovertemplate = paste0(lvl, " hazard: <b>%{y}</b><extra></extra>")
      )
    }
    p %>%
      layout(
        barmode       = "group",
        paper_bgcolor = "rgba(0,0,0,0)",
        plot_bgcolor  = "#0d1427",
        font   = list(family = "'IBM Plex Mono', monospace", color = "#6a7a8a", size = 11),
        xaxis  = list(
          gridcolor = "#1a2540", zerolinecolor = "#1a2540",
          tickfont  = list(color = "#5a6a7a", size = 10),
          title     = ""
        ),
        yaxis  = list(
          gridcolor = "#1a2540", zerolinecolor = "#1a2540",
          range     = c(0, 100),
          title     = list(text = "Surge Risk Score", font = list(color = "#3a4a5c", size = 10)),
          tickfont  = list(color = "#5a6a7a", size = 10)
        ),
        legend = list(
          bgcolor     = "rgba(17,24,39,0.9)",
          bordercolor = "#1e2d4a", borderwidth = 1,
          font        = list(color = "#8899aa", size = 10),
          x = 0.02, y = 0.98
        ),
        annotations = ann,
        bargap = 0.25,
        margin = list(l = 60, r = 10, t = if (length(ann)) 30 else 10, b = 40)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # ---- Forecast table ----
  output$forecast_table <- DT::renderDT({
    wx <- live_wx_rv()
    df <- build_live_forecast(wx)
    if (is.null(df)) df <- forecast_df
    DT::datatable(
      df,
      rownames  = FALSE,
      selection = "none",
      class     = "stripe",
      options   = list(
        pageLength = 10,
        dom        = "t",
        scrollX    = FALSE,
        autoWidth  = TRUE,
        columnDefs = list(
          list(width = "85px",  targets = 0, className = "dt-center"),
          list(width = "95px",  targets = 1, className = "dt-center"),
          list(width = "85px",  targets = 2, className = "dt-center"),
          list(targets = 3)
        )
      )
    ) %>%
      DT::formatStyle(
        "Risk Level",
        target          = "row",
        backgroundColor = styleEqual(
          c("CRITICAL","HIGH","MODERATE","LOW"),
          c("rgba(230,57,70,0.12)","rgba(244,162,97,0.09)","rgba(244,162,97,0.05)","rgba(45,198,83,0.07)")
        )
      ) %>%
      DT::formatStyle("Risk Level",
        color      = styleEqual(c("CRITICAL","HIGH","MODERATE","LOW"),
                                c("#e63946","#f4a261","#f4a261","#2dc653")),
        fontWeight = "bold"
      )
  }, server = FALSE)

  observeEvent(input$goto_evacuation, {
    updateTabItems(session, "active_tab", "evacuation")
  }, ignoreInit = TRUE)

  # ---- Evacuation map ----
  evac_pop_shown <- reactiveVal(FALSE)

  # Tab-gated for the same reason as metro_map: re-send the map data on
  # every visit so a copy dropped while the pane was hidden can't strand
  # the map as an empty gray canvas.
  output$evac_map <- renderLeaflet({
    req(input$active_tab == "evacuation")
    ec_popup_col  <- ifelse(ec_status == "OPEN", "#2dc653",
                      ifelse(ec_status == "FULL", "#e63946", "#f4a261"))
    ec_marker_col <- ifelse(ec_status == "OPEN", "green",
                      ifelse(ec_status == "FULL", "red", "orange"))
    m <- leaflet() %>%
      setView(lng = 121.0437, lat = 14.6760, zoom = 12) %>%
      add_dark_tiles() %>%
      addAwesomeMarkers(
        lng  = ec_lon, lat = ec_lat,
        icon = awesomeIcons(icon = "home", iconColor = "#ffffff",
                            library = "fa", markerColor = ec_marker_col),
        popup = popup_html(paste0(
          "<b style='color:", ec_popup_col, ";font-size:13px;'>", ec_names, "</b><br><br>",
          "<span style='color:#3a4a5c;'>&#x1F4CD; </span>", ec_addr, "<br>",
          "<span style='color:#3a4a5c;'>Capacity: </span>",
          "<b style='color:#48cae4;'>", format(ec_cap, big.mark = ","), "</b><br>",
          "<span style='color:#3a4a5c;'>Status: </span>",
          "<b style='color:", ec_popup_col, ";'>", ec_status, "</b>"
        ), padding = "10px 14px", min_width = 210),
        label = ec_names,
        group = "Centers"
      )
    m <- add_pop_density(m, group = "Pop Density", fill_opacity = 0.25,
                         opacity = 0.45, include_popups = FALSE)
    # Restore the active route across re-renders (isolate: live updates
    # go through leafletProxy in the active_route observer)
    route <- isolate(active_route())
    if (!is.null(route) && !is.na(route$origin_lat)) {
      m <- add_route_layers(m, route) %>%
        fitBounds(
          lng1 = min(route$origin_lon, route$dest_lon) - 0.012,
          lat1 = min(route$origin_lat, route$dest_lat) - 0.012,
          lng2 = max(route$origin_lon, route$dest_lon) + 0.012,
          lat2 = max(route$origin_lat, route$dest_lat) + 0.012
        )
    }
    # Respect the current toggle state across re-renders (isolate: the
    # toggle button updates the live map through leafletProxy)
    if (isolate(evac_pop_shown())) m else m %>% hideGroup("Pop Density")
  })

  observeEvent(input$toggle_evac_pop, {
    shown <- !evac_pop_shown()
    evac_pop_shown(shown)
    if (shown) {
      leafletProxy("evac_map") %>% showGroup("Pop Density")
      shinyjs::addClass(id = "toggle_evac_pop", class = "pill-active")
      updateActionButton(session, "toggle_evac_pop", label = "Hide Population Density")
    } else {
      leafletProxy("evac_map") %>% hideGroup("Pop Density")
      shinyjs::removeClass(id = "toggle_evac_pop", class = "pill-active")
      updateActionButton(session, "toggle_evac_pop", label = "Show Population Density")
    }
  })

  # ---- Evacuation center cards ----
  output$evac_center_cards <- renderUI({
    cards <- lapply(seq_along(ec_names), function(i) {
      occ     <- ec_occ_pct[i]
      bar_col <- if (occ >= 90) "#e63946" else if (occ >= 60) "#f4a261" else "#2dc653"
      st      <- ec_status[i]
      bdg_col <- if (st == "OPEN") "#2dc653" else if (st == "FULL") "#e63946" else "#f4a261"
      bdg_bg  <- if (st == "OPEN") "rgba(45,198,83,0.15)"
                 else if (st == "FULL") "rgba(230,57,70,0.15)"
                 else "rgba(244,162,97,0.15)"
      div(class = "evac-center-card",
        div(class = "evac-center-header",
          div(class = "evac-center-name", ec_names[i]),
          span(class = "evac-status-badge",
               style = paste0("color:", bdg_col, ";background:", bdg_bg, ";"), st)
        ),
        div(class = "evac-center-addr",
            HTML(paste0("&#x1F4CD;&nbsp;", ec_addr[i]))),
        div(class = "evac-capacity-row",
          span(class = "evac-cap-label", "CAPACITY"),
          span(class = "evac-cap-val",
               paste0(format(ec_occ_n[i], big.mark = ","),
                      " / ", format(ec_cap[i], big.mark = ",")))
        ),
        div(class = "evac-progress-wrap",
          div(class = "evac-progress-bar",
              style = paste0("width:", occ, "%;background:", bar_col, ";"))
        ),
        div(style = "display:flex;justify-content:space-between;align-items:center;margin-top:8px;",
          span(class = "evac-occ-pct", style = paste0("color:", bar_col, ";"),
               paste0(occ, "% Occupied")),
          tags$a(
            href   = paste0("https://www.google.com/maps/search/?api=1&query=",
                            ec_lat[i], ",", ec_lon[i]),
            target = "_blank",
            class  = "get-directions-btn",
            HTML("&#x1F5FA;&nbsp;GET DIRECTIONS")
          )
        )
      )
    })
    do.call(tagList, cards)
  })

  # ---- Evacuation route selector (choices are static; handled in ui.R) ----

  # ---- Evacuation route state ----
  # Set by either the barangay dropdown or browser geolocation
  active_route <- reactiveVal(NULL)

  observeEvent(input$route_bgy, {
    if (identical(input$route_bgy, "-- Select Barangay --")) {
      # Skip the programmatic reset that follows a geolocated route
      if (!identical(active_route()$source, "geo")) active_route(NULL)
    } else {
      route <- evac_routes[[input$route_bgy]]
      route$source <- "bgy"
      active_route(route)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$user_location, {
    loc <- input$user_location
    req(loc$lat, loc$lng)
    # Nearest OPEN center; fall back to STANDBY if none are open
    cand <- which(ec_status == "OPEN")
    if (length(cand) == 0) cand <- which(ec_status == "STANDBY")
    if (length(cand) == 0) cand <- seq_along(ec_names)
    d       <- geo_distance_km(loc$lat, loc$lng, ec_lat[cand], ec_lon[cand])
    best    <- cand[which.min(d)]
    dist_km <- min(d)
    active_route(list(
      origin = "Your Location", dest = ec_names[best],
      time   = max(5, ceiling(dist_km / 18 * 60 + 4)),
      desc   = paste0("Nearest ", ec_status[best], " center — ",
                      sprintf("%.1f", dist_km), " km from your position — ",
                      ec_addr[best]),
      origin_lat = loc$lat, origin_lon = loc$lng,
      dest_lat   = ec_lat[best], dest_lon = ec_lon[best],
      source = "geo"
    ))
    # Reset the dropdown so the two selectors don't disagree
    updateSelectInput(session, "route_bgy", selected = "-- Select Barangay --")
    showNotification(
      paste0("Located you ", sprintf("%.1f", dist_km), " km from ", ec_names[best]),
      type = "message", duration = 5
    )
  })

  observeEvent(input$user_location_error, {
    showNotification(
      paste0("Could not get your location: ", input$user_location_error),
      type = "error", duration = 8
    )
  })

  # ---- Evacuation route on the map ----
  observeEvent(active_route(), {
    route <- active_route()
    proxy <- leafletProxy("evac_map") %>% clearGroup("Route")
    if (!is.null(route) && !is.na(route$origin_lat)) {
      proxy %>%
        add_route_layers(route) %>%
        flyToBounds(
          lng1 = min(route$origin_lon, route$dest_lon) - 0.012,
          lat1 = min(route$origin_lat, route$dest_lat) - 0.012,
          lng2 = max(route$origin_lon, route$dest_lon) + 0.012,
          lat2 = max(route$origin_lat, route$dest_lat) + 0.012
        )
    } else {
      proxy %>% flyTo(lng = 121.0437, lat = 14.6760, zoom = 12)
    }
  }, ignoreNULL = FALSE, ignoreInit = TRUE)

  # ---- Evacuation route card ----
  output$route_card <- renderUI({
    route <- active_route()
    if (is.null(route)) {
      return(div(class = "route-placeholder",
                 "SELECT A BARANGAY OR USE MY LOCATION TO VIEW EVACUATION ROUTE"))
    }
    div(class = "route-card",
      div(class = "route-header",
        div(class = "route-origin",
          HTML(paste0(
            '<span style="color:#3a4a5c;font-size:9px;letter-spacing:2px;display:block;margin-bottom:3px;">FROM</span>',
            route$origin))
        ),
        div(class = "route-arrow", HTML("&#10230;")),
        div(class = "route-dest",
          HTML(paste0(
            '<span style="color:#3a4a5c;font-size:9px;letter-spacing:2px;display:block;margin-bottom:3px;">TO</span>',
            route$dest))
        )
      ),
      div(class = "route-time",
        HTML(paste0(
          '<span style="color:#3a4a5c;">Est. Travel Time:&nbsp;</span>',
          '<span style="color:#2dc653;font-weight:bold;">', route$time, ' min</span>'))
      ),
      div(class = "route-desc", route$desc)
    )
  })

  # ---- Emergency modal ----
  observeEvent(input$declare_emergency, {
    emergency_state(TRUE)
    shinyjs::show("emergency_modal")
  })
  observeEvent(input$dismiss_emergency, {
    shinyjs::hide("emergency_modal")
  })
}
