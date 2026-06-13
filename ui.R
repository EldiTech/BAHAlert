ui <- dashboardPage(
  skin = "black",

  dashboardHeader(
    title = tags$div(
      class = "live-brand",
      tags$span(class = "live-brand-mark", "BA"),
      tags$span(
        class = "live-brand-copy",
        tags$span(class = "live-brand-name", "BAHAALERT"),
        tags$span(class = "live-brand-sub", "PH COMMAND")
      )
    ),
    titleWidth = 240,
    tags$li(
      class = "dropdown live-nav-shell",
      tags$div(
        class = "live-nav-panel",
        tags$div(
          class = "live-nav-unit live-nav-health-unit",
          tags$span(class = "live-nav-eyebrow", "Feed Status"),
          uiOutput("live_nav_health", inline = TRUE)
        ),
        tags$div(
          class = "live-nav-unit live-nav-city-unit",
          tags$span(class = "live-nav-eyebrow", "City"),
          tags$select(
            id = "city_select",
            class = "live-city-select",
            disabled = "disabled",
            title = "Only Quezon City data is available in this prototype.",
            tags$option("Quezon City", selected = "selected"),
            tags$option("Metro Manila", disabled = "disabled"),
            tags$option("Cebu",         disabled = "disabled"),
            tags$option("Davao",        disabled = "disabled")
          )
        ),
        tags$div(
          class = "live-nav-unit live-nav-clock-unit",
          tags$span(id = "live_badge", class = "live-pulse-label",
            tags$span(class = "live-pulse-dot"),
            "LIVE"
          ),
          tags$span(id = "live_clock", class = "live-clock-value", "00:00:00"),
          tags$span(id = "live_date", class = "live-date-value", "SYNCING")
        ),
        actionButton(
          "declare_emergency",
          tagList(icon("exclamation-triangle"), tags$span("Declare Emergency")),
          class = "emergency-nav-btn"
        )
      )
    )
  ),

  dashboardSidebar(
    width = 240,
    sidebarMenu(
      id = "active_tab",
      menuItem("Overview",      tabName = "overview",   icon = icon("tachometer-alt")),
      menuItem("Live Monitor",  tabName = "live",       icon = icon("satellite-dish")),
      menuItem("Heatmap",       tabName = "heatmap",    icon = icon("map")),
      menuItem("Flood Monitor", tabName = "flood",      icon = icon("tint")),
      menuItemOutput("alerts_menu"),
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
      tags$link(rel = "icon", type = "image/x-icon", href = "favicon.ico"),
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
          DT::DTOutput("priority_table")
        )
      ),

      # ---- HEATMAP ----
      tabItem(tabName = "heatmap",
        div(class = "section-label", "DISASTER HEATMAP — QUEZON CITY"),
        div(class = "layer-toggles",
          actionButton("toggle_flood", "Flood Risk",         class = "pill-btn pill-active"),
          actionButton("toggle_quake", "Earthquake Zones",   class = "pill-btn"),
          actionButton("toggle_land",  "Landslide",          class = "pill-btn"),
          actionButton("toggle_pop",   "Population Density", class = "pill-btn"),
          actionButton("toggle_surge", "Storm Surge",        class = "pill-btn")
        ),
        leafletOutput("metro_map", width = "100%", height = "520px"),
        uiOutput("layer_info_panel")
      ),

      # ---- FLOOD MONITOR ----
      tabItem(tabName = "flood",
        div(class = "section-label", "FLOOD-PRONE AREA MONITOR"),
        div(class = "filter-row",
          fluidRow(
            column(3,
              selectInput("flood_search", "Barangay",
                          choices  = c("All Barangays" = "", sort(unique(flood_df$Barangay))),
                          selected = "",
                          width    = "100%")
            ),
            column(3,
              selectInput("district_filter", "District",
                          choices  = c("All Districts" = "", sort(unique(flood_df$District))),
                          selected = "", width = "100%")
            ),
            column(3,
              selectInput("risk_filter", "Risk Level",
                          choices  = c("All" = "All", "Critical" = "Critical",
                                       "Warning" = "Warning", "Normal" = "Normal"),
                          selected = "All", width = "100%")
            ),
            column(3,
              div(class = "filter-action-wrap",
                actionButton("clear_flood_filters", "Clear Filters", class = "pill-btn clear-filter-btn")
              )
            )
          )
        ),
        uiOutput("flood_bgy_detail"),
        div(class = "risk-chart-card",
          div(class = "chart-sub-label", "River Water Level Trend: Past 7 Days"),
          plotlyOutput("river_trend", height = "260px")
        ),
        DT::DTOutput("flood_table")
      ),

      # ---- LIVE MONITOR ----
      tabItem(tabName = "live", live_monitor_ui()),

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
              div(class = "chart-sub-label", "Flood Risk Score by Scenario (Return Period × Depth)"),
              plotlyOutput("risk_bar", height = "260px")
            ),
            div(class = "risk-chart-card",
              div(class = "chart-sub-label", "Storm Surge Hazard by Advisory Level — Quezon Province"),
              div(class = "chart-note", "Quezon Province coastal storm surge advisories - not Quezon City flood data."),
              plotlyOutput("surge_bar", height = "260px")
            )
          ),
          column(5,
            uiOutput("city_risk_gauge"),
            div(class = "risk-chart-card",
              div(style = "display:flex;justify-content:space-between;align-items:center;gap:12px;margin-bottom:12px;",
                div(class = "chart-sub-label", style = "margin-bottom:0;", "Predicted Risk: Next 48 Hours"),
                actionButton("goto_evacuation", "Open Evacuation", class = "pill-btn")
              ),
              DT::DTOutput("forecast_table")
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
              div(class = "route-controls",
                selectInput("route_bgy", label = NULL,
                  choices  = c("-- Select Barangay --",
                               "Commonwealth","Batasan Hills","Payatas","Holy Spirit",
                               "Pasong Tamo","Bagong Silangan","Tandang Sora","Sauyo",
                               "Matandang Balara","Culiat","Novaliches","Fairview"),
                  selected = "-- Select Barangay --",
                  width    = "100%"),
                actionButton("locate_me", HTML("&#x1F4CD;&nbsp;Use My Location"),
                             class = "pill-btn locate-btn")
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
      uiOutput("system_status", inline = TRUE)
    )
  )
)
