# Shared dark Carto basemap used by every leaflet map
add_dark_tiles <- function(map) {
  addTiles(map,
    urlTemplate = "https://{s}.basemaps.cartocdn.com/dark_all/{z}/{x}/{y}{r}.png",
    attribution = "© OpenStreetMap © CARTO",
    options = tileOptions(subdomains = "abcd", maxZoom = 19)
  )
}

server <- function(input, output, session) {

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

  # ---- Priority barangays (composite risk index) ----
  output$priority_table <- DT::renderDataTable({
    DT::datatable(
      priority_df,
      rownames  = FALSE,
      selection = "none",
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

  # ---- Heatmap ----
  output$metro_map <- renderLeaflet({
    leaflet() %>%
      # covers QC barangays AND the southern flood hazard zones (~14.37°N)
      fitBounds(lng1 = 120.95, lat1 = 14.33, lng2 = 121.16, lat2 = 14.79) %>%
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
          "<b style='color:#9b59b6;'>Magnitude ", eq_mag, "</b>"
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
      addCircleMarkers(
        lng = pop_lon, lat = pop_lat, radius = pop_rad,
        color = "#f9c74f", fillColor = "#f9c74f",
        fillOpacity = 0.38, weight = 1, opacity = 0.7,
        popup = popup_html(paste0(
          "<b style='color:#f9c74f;'>", format(pop_dens, big.mark = ","), "/km²</b>"
        )),
        group = "Population Density"
      ) %>%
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
      addControl(html = legend_html, position = "bottomright") %>%
      hideGroup("Earthquake Zones") %>%
      hideGroup("Landslide") %>%
      hideGroup("Population Density") %>%
      hideGroup("Storm Surge")
  })

  # ---- Heatmap layer toggles ----
  layer_shown <- reactiveValues(
    toggle_flood = TRUE, toggle_quake = FALSE, toggle_land = FALSE,
    toggle_pop = FALSE, toggle_surge = FALSE
  )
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
    if (layer_shown$toggle_surge) {
      leafletProxy("metro_map") %>%
        showGroup("Storm Surge") %>%
        flyToBounds(lng1 = 122.49, lat1 = 13.13, lng2 = 122.72, lat2 = 13.28)
      shinyjs::addClass(id = "toggle_surge", class = "pill-active")
    } else {
      leafletProxy("metro_map") %>%
        hideGroup("Storm Surge") %>%
        flyToBounds(lng1 = 120.95, lat1 = 14.33, lng2 = 121.16, lat2 = 14.79)
      shinyjs::removeClass(id = "toggle_surge", class = "pill-active")
    }
  })

  # ---- Flood monitor table ----
  flood_filtered <- reactive({
    df <- flood_df
    if (!is.null(input$risk_filter) && input$risk_filter != "All") {
      df <- df[df[["Risk Level"]] == input$risk_filter, , drop = FALSE]
    }
    if (!is.null(input$flood_search) && nchar(trimws(input$flood_search)) > 0) {
      df <- df[df$Barangay == input$flood_search, , drop = FALSE]
    }
    df
  })

  output$flood_table <- DT::renderDataTable({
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
        color = "#48cae4", fontWeight = "bold",
        fontFamily = "'IBM Plex Mono', monospace"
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

  # ---- Alert acknowledgement ----
  acked_alerts <- reactiveVal(integer(0))

  for (i in seq_along(alerts)) {
    local({
      idx <- i
      observeEvent(input[[paste0("ack_", idx)]], {
        acked_alerts(union(acked_alerts(), idx))
      }, ignoreInit = TRUE)
    })
  }

  output$alert_cards <- renderUI({
    f    <- alert_filter()
    idxs <- if (f == "ALL") seq_along(alerts)
            else which(vapply(alerts, function(a) a$sev == f, logical(1)))
    if (length(idxs) == 0) {
      div(style = "text-align:center;padding:60px 0;color:#2e3d50;font-family:'IBM Plex Mono',monospace;font-size:12px;letter-spacing:2px;",
          "NO ALERTS MATCHING SELECTED FILTER")
    } else {
      do.call(tagList, lapply(idxs, function(i)
        make_alert_card(alerts[[i]], i, acked = i %in% acked_alerts())))
    }
  })

  # ---- Risk Analysis charts ----
  output$risk_bar <- renderPlotly({
    plot_ly(
      x = districts, y = risk_scores, type = "bar",
      marker = list(color = bar_colors, line = list(width = 0)),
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
          title         = ""
        ),
        yaxis   = list(
          gridcolor    = "#1a2540", zerolinecolor = "#1a2540",
          range        = c(0, 100),
          title        = list(text = "Risk Score", font = list(color = "#3a4a5c", size = 10)),
          tickfont     = list(color = "#5a6a7a", size = 10)
        ),
        bargap     = 0.35,
        showlegend = FALSE,
        margin     = list(l = 50, r = 10, t = 10, b = 70)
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
    hazard_colors <- c("Low" = "#2dc653", "Medium" = "#f4a261", "High" = "#e63946")
    p <- plot_ly()
    for (lvl in names(hazard_colors)) {
      d <- surge_raw[surge_raw$hazard_level == lvl, ]
      p <- add_trace(p,
        x = d$storm_surge_advisory, y = d$surge_risk_score, type = "bar",
        name = lvl,
        marker = list(color = hazard_colors[[lvl]], line = list(width = 0)),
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
        bargap = 0.25,
        margin = list(l = 60, r = 10, t = 10, b = 40)
      ) %>%
      config(displayModeBar = FALSE)
  })

  # ---- Forecast table ----
  output$forecast_table <- DT::renderDataTable({
    DT::datatable(
      forecast_df,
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

  # ---- Evacuation map ----
  evac_pop_shown <- reactiveVal(FALSE)

  output$evac_map <- renderLeaflet({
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
    if (length(pop_lat) > 0 && length(pop_lat) == length(pop_lon)) {
      m <- m %>% addCircleMarkers(
        lng = pop_lon, lat = pop_lat, radius = pop_rad,
        color = "#f9c74f", fillColor = "#f9c74f",
        fillOpacity = 0.25, weight = 1, opacity = 0.45,
        group = "Pop Density"
      )
    }
    m %>% hideGroup("Pop Density")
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

  # ---- Evacuation route selector ----
  output$route_bgy_select <- renderUI({
    choices <- c("-- Select Barangay --", names(evac_routes))
    selectInput("route_bgy", "Select Your Barangay",
                choices  = choices,
                selected = "-- Select Barangay --",
                width    = "55%")
  })

  # ---- Evacuation route on the map ----
  observeEvent(input$route_bgy, {
    proxy <- leafletProxy("evac_map") %>% clearGroup("Route")
    route <- if (!is.null(input$route_bgy)) evac_routes[[input$route_bgy]] else NULL
    if (!is.null(route) && !is.na(route$origin_lat)) {
      proxy %>%
        addCircleMarkers(
          lng = route$origin_lon, lat = route$origin_lat, radius = 8,
          color = "#48cae4", fillColor = "#48cae4",
          fillOpacity = 0.9, weight = 2,
          label = paste0("FROM: ", route$origin),
          group = "Route"
        ) %>%
        addPolylines(
          lng = c(route$origin_lon, route$dest_lon),
          lat = c(route$origin_lat, route$dest_lat),
          color = "#48cae4", weight = 3, opacity = 0.9, dashArray = "8,6",
          label = paste0(route$origin, " → ", route$dest, " (", route$time, " min)"),
          group = "Route"
        ) %>%
        flyToBounds(
          lng1 = min(route$origin_lon, route$dest_lon) - 0.012,
          lat1 = min(route$origin_lat, route$dest_lat) - 0.012,
          lng2 = max(route$origin_lon, route$dest_lon) + 0.012,
          lat2 = max(route$origin_lat, route$dest_lat) + 0.012
        )
    } else {
      proxy %>% flyTo(lng = 121.0437, lat = 14.6760, zoom = 12)
    }
  }, ignoreInit = TRUE)

  # ---- Evacuation route card ----
  output$route_card <- renderUI({
    bgy <- input$route_bgy
    if (is.null(bgy) || bgy == "-- Select Barangay --") {
      return(div(class = "route-placeholder",
                 "SELECT A BARANGAY TO VIEW EVACUATION ROUTE"))
    }
    route <- evac_routes[[bgy]]
    if (is.null(route)) return(NULL)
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
    shinyjs::show("emergency_modal")
  })
  observeEvent(input$dismiss_emergency, {
    shinyjs::hide("emergency_modal")
  })
}
