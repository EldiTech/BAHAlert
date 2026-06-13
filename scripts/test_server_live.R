# Headless check: live feeds populate the Live Monitor outputs and the
# Alerts feed stays dataset-only (run from project root)
source("global.R")
source("server.R")

shiny::testServer(server, {
  session$flushReact()

  cat("weather rv ok:", !is.null(live_wx_rv()),
      "| quake rv rows:", if (is.null(live_eq_rv())) NA else nrow(live_eq_rv()),
      "| surge rv ok:", !is.null(live_surge_rv()), "\n")
  cat("status:", paste(names(live_status_rv()),
      unlist(lapply(live_status_rv(), format)), collapse = " | "), "\n")

  # Alerts feed must contain ONLY the dataset alerts (live data is on its own tab)
  stopifnot(length(current_alerts()) == length(base_alerts))
  cat("current_alerts:", length(current_alerts()), "(dataset-only: OK)\n")
  cat("counts:", paste(names(alert_counts()), alert_counts(), collapse = ", "), "\n")

  # Live Monitor outputs render without error
  for (o in c("live_feed_status", "live_weather_panel", "live_surge_panel",
              "live_quake_list")) {
    html <- output[[o]]$html
    cat(o, "renders:", !is.null(html) && nchar(html) > 0, "\n")
  }
  invisible(output$live_rain_chart)  # errors here would stop the test
  cat("live_rain_chart renders: TRUE\n")
})
cat("testServer OK\n")
