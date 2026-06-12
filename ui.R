ui <- dashboardPage(
  skin = "black",

  dashboardHeader(
    title = tags$span(
      HTML("&#9730;&nbsp;BAHAALERT PH"),
      style = "color:#e63946;font-weight:800;font-family:'Syne',sans-serif;letter-spacing:2px;font-size:15px;"
    ),
    titleWidth = 240,
    tags$li(
      class = "dropdown",
      style = "padding:10px 12px;display:flex;align-items:center;",
      tags$div(
        style = "display:flex;align-items:center;gap:8px;",
        tags$span("CITY:", style = "color:#3a4a5c;font-size:10px;font-family:'Syne',sans-serif;letter-spacing:2px;"),
        tags$select(
          id = "city_select",
          style = "background:#0d1427;border:1px solid #1e2d4a;color:#48cae4;padding:5px 10px;font-family:'Syne',sans-serif;font-size:12px;border-radius:4px;cursor:pointer;outline:none;",
          tags$option("Quezon City", selected = "selected"),
          tags$option("Metro Manila (soon)", disabled = "disabled"),
          tags$option("Cebu (soon)",         disabled = "disabled"),
          tags$option("Davao (soon)",        disabled = "disabled")
        )
      )
    ),
    tags$li(
      class = "dropdown",
      style = "padding:10px 20px;display:flex;align-items:center;",
      tags$div(
        style = "display:flex;align-items:center;gap:14px;",
        tags$span(id = "live_badge", HTML("&#9679;&nbsp;LIVE"),
          style = "color:#e63946;font-family:'IBM Plex Mono',monospace;font-size:11px;font-weight:bold;letter-spacing:2px;"),
        tags$span(id = "live_clock", "00:00:00",
          style = "color:#48cae4;font-family:'IBM Plex Mono',monospace;font-size:14px;letter-spacing:2px;min-width:75px;")
      )
    ),
    tags$li(
      class = "dropdown",
      style = "padding:6px 16px;display:flex;align-items:center;",
      actionButton("declare_emergency", HTML("&#9888;&nbsp;DECLARE EMERGENCY"),
                   class = "emergency-nav-btn")
    )
  ),

  dashboardSidebar(
    width = 240,
    sidebarMenu(
      id = "active_tab",
      menuItem("Overview",      tabName = "overview",   icon = icon("tachometer-alt")),
      menuItem("Heatmap",       tabName = "heatmap",    icon = icon("map")),
      menuItem("Flood Monitor", tabName = "flood",      icon = icon("tint")),
      menuItem("Alerts",        tabName = "alerts",     icon = icon("bell")),
      menuItem("Risk Analysis", tabName = "risk",       icon = icon("chart-line")),
      menuItem("Evacuation",    tabName = "evacuation", icon = icon("running"))
    )
  ),

  dashboardBody(
    useShinyjs(),

    tags$head(
      tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      tags$link(rel = "preconnect", href = "https://fonts.gstatic.com"),
      tags$link(rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Syne:wght@400;700;800&family=IBM+Plex+Mono:wght@400;700&display=swap"),
      tags$link(rel = "stylesheet", href = "styles.css"),
      tags$script(src = "clock.js")
    ),

    tabItems(

      # ---- OVERVIEW ----
      tabItem(tabName = "overview",
        div(class = "section-label", "SITUATIONAL OVERVIEW"),
        uiOutput("overview_kpis"),
        div(class = "risk-chart-card", style = "padding-bottom:16px;",
          div(class = "chart-sub-label",
              "Priority Barangays — Composite Risk Index (Flood Proximity × Vulnerability)"),
          DT::dataTableOutput("priority_table")
        )
      ),

      # ---- HEATMAP ----
      tabItem(tabName = "heatmap",
        div(class = "section-label", "DISASTER HEATMAP — METRO MANILA"),
        div(class = "layer-toggles",
          actionButton("toggle_flood", "Flood Risk",         class = "pill-btn pill-active"),
          actionButton("toggle_quake", "Earthquake Zones",   class = "pill-btn"),
          actionButton("toggle_land",  "Landslide",          class = "pill-btn"),
          actionButton("toggle_pop",   "Population Density", class = "pill-btn"),
          actionButton("toggle_surge", "Storm Surge",        class = "pill-btn")
        ),
        leafletOutput("metro_map", width = "100%", height = "520px")
      ),

      # ---- FLOOD MONITOR ----
      tabItem(tabName = "flood",
        div(class = "section-label", "FLOOD-PRONE AREA MONITOR"),
        div(class = "filter-row",
          fluidRow(
            column(4,
              selectInput("flood_search", "Barangay",
                          choices  = c("All Barangays" = "", sort(top_vuln$barangay)),
                          selected = "",
                          width    = "100%")
            ),
            column(3,
              selectInput("risk_filter", "Risk Level",
                          choices  = c("All" = "All", "Critical" = "Critical",
                                       "Warning" = "Warning", "Normal" = "Normal"),
                          selected = "All", width = "100%")
            )
          )
        ),
        DT::dataTableOutput("flood_table")
      ),

      # ---- ALERTS ----
      tabItem(tabName = "alerts",
        div(class = "section-label", "EMERGENCY ALERT FEED"),
        div(class = "alert-filter-bar",
          actionButton("af_all",      "ALL",      class = "alert-filter-btn active-filter"),
          actionButton("af_critical", "CRITICAL", class = "alert-filter-btn"),
          actionButton("af_warning",  "WARNING",  class = "alert-filter-btn"),
          actionButton("af_info",     "INFO",     class = "alert-filter-btn")
        ),
        uiOutput("alert_cards")
      ),

      # ---- RISK ANALYSIS ----
      tabItem(tabName = "risk",
        div(class = "section-label", "RISK ANALYSIS & DISASTER PREDICTION"),
        fluidRow(
          column(7,
            div(class = "risk-chart-card",
              div(class = "chart-sub-label", "Flood Risk Score by District"),
              plotlyOutput("risk_bar", height = "260px")
            ),
            div(class = "risk-chart-card",
              div(class = "chart-sub-label", "River Water Level Trend: Past 7 Days"),
              plotlyOutput("river_trend", height = "260px")
            ),
            div(class = "risk-chart-card",
              div(class = "chart-sub-label", "Storm Surge Hazard by Advisory Level — Quezon Province"),
              plotlyOutput("surge_bar", height = "260px")
            )
          ),
          column(5,
            HTML(gauge_html),
            div(class = "risk-chart-card",
              div(class = "chart-sub-label", "Predicted Risk: Next 48 Hours"),
              DT::dataTableOutput("forecast_table")
            )
          )
        )
      ),

      # ---- EVACUATION ----
      tabItem(tabName = "evacuation",
        div(class = "section-label", "EVACUATION PLANNING CENTER"),

        # Stat cards row
        fluidRow(
          column(4, div(class = "kpi-card kpi-green",
            div(class = "kpi-label", "Total Centers Open"),
            div(class = "kpi-number kpi-number-sm", total_centers_open),
            div(class = "kpi-sublabel", paste0("of ", length(ec_names), " registered centers")),
            div(class = "kpi-bg-icon", "⛺")
          )),
          column(4, div(class = "kpi-card kpi-cyan",
            div(class = "kpi-label", "Total Capacity"),
            div(class = "kpi-number kpi-number-sm", total_capacity),
            div(class = "kpi-sublabel", "persons across all centers"),
            div(class = "kpi-bg-icon", "\U0001f465")
          )),
          column(4, div(class = "kpi-card kpi-amber",
            div(class = "kpi-label", "Current Occupancy"),
            div(class = "kpi-number kpi-number-sm", paste0(avg_occupancy, "%")),
            div(class = "kpi-sublabel", "average across all centers"),
            div(class = "kpi-bg-icon", "\U0001f4ca")
          ))
        ),

        # Map + center list
        fluidRow(
          # Left 55% — map + routes
          column(7,
            div(class = "risk-chart-card",
              div(style = "display:flex;justify-content:space-between;align-items:center;margin-bottom:12px;",
                div(class = "chart-sub-label", "EVACUATION CENTER LOCATIONS"),
                actionButton("toggle_evac_pop", "Show Population Density", class = "pill-btn")
              ),
              leafletOutput("evac_map", width = "100%", height = "390px")
            ),
            div(class = "risk-chart-card",
              div(class = "chart-sub-label", "RECOMMENDED EVACUATION ROUTES"),
              div(class = "filter-row", style = "margin-bottom:10px;",
                uiOutput("route_bgy_select")
              ),
              uiOutput("route_card")
            )
          ),
          # Right 45% — center cards
          column(5,
            div(class = "chart-sub-label", style = "margin-bottom:14px;", "EVACUATION CENTER STATUS"),
            uiOutput("evac_center_cards")
          )
        )
      )
    ),

    # Emergency modal overlay (hidden by default)
    shinyjs::hidden(
      div(id = "emergency_modal",
        div(class = "emergency-overlay",
          div(class = "emergency-modal-box",
            div(class = "emergency-siren", HTML("&#128680;")),
            div(class = "emergency-title", "EMERGENCY DECLARED"),
            div(class = "emergency-msg",
              "All emergency protocols have been activated.",
              tags$br(),
              "Evacuation orders are now in effect for all high-risk zones.",
              tags$br(),
              "Evacuation centers are on full standby.",
              tags$br(),
              "Emergency services are being dispatched to critical areas."
            ),
            actionButton("dismiss_emergency", "DISMISS", class = "dismiss-btn")
          )
        )
      )
    ),

    tags$div(class = "status-bar",
      tags$span(tags$span("LAST UPDATED:"), tags$span(class = "status-highlight", paste0(" ", last_updated))),
      tags$span(class = "status-sep", "|"),
      tags$span("SOURCE: PAGASA / PhilGIS"),
      tags$span(class = "status-sep", "|"),
      tags$span(tags$span(class = "status-dot"), tags$span(class = "status-ok", "SYSTEM OPERATIONAL"))
    )
  )
)
