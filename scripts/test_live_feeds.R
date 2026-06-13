# Quick standalone check of live_feeds.R (run from project root)
source("live_feeds.R")

wx <- fetch_live_weather()
eq <- fetch_live_quakes()
sg <- fetch_live_surge()

cat("weather ok:", !is.null(wx),
    "| quake rows:", if (is.null(eq)) NA else nrow(eq),
    "| surge ok:", !is.null(sg), "\n")

if (!is.null(wx)) {
  cat("QC now:", wx$condition, wx$temp, "C | 24h rain:",
      round(wx$rain_total_24h, 1), "mm | peak:", round(wx$rain_peak_mmh, 1), "mm/h\n")
  cat("rain_series rows:", nrow(wx$rain_series),
      "| 48h windows:", length(wx$rain_windows_48h), "\n")
}
if (!is.null(eq) && nrow(eq) > 0) {
  cat("strongest quake: M", eq$mag[1], "-", eq$place[1], "\n")
}
if (!is.null(sg)) {
  cat("coast waves:", sg$wave_now, "m now /", round(sg$wave_peak, 1),
      "m 24h peak | SSA proxy:", sg$ssa_active, "\n")
}

fc <- build_live_forecast(wx)
cat("live forecast rows:", if (is.null(fc)) NA else nrow(fc), "\n")
cat("live-adjusted scores (50,70):", live_flood_scores(wx, c(50, 70)), "\n")
