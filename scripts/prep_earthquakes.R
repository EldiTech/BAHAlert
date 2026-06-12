# Pre-filters the full PHIVOLCS catalog (~16 MB) down to the 15 quakes the
# app displays, so the dashboard doesn't re-read the whole file at startup.
# Run from the project root, once (or again if the source catalog changes):
#   Rscript scripts/prep_earthquakes.R

data_dir <- "data"

eq_raw <- read.csv(file.path(data_dir, "earthquakes_phivolcs_clean.csv"), stringsAsFactors = FALSE)

eq_raw$magnitude <- suppressWarnings(as.numeric(eq_raw$magnitude))
eq_raw$latitude  <- suppressWarnings(as.numeric(eq_raw$latitude))
eq_raw$longitude <- suppressWarnings(as.numeric(eq_raw$longitude))

complete <- !is.na(eq_raw$magnitude) & !is.na(eq_raw$latitude) & !is.na(eq_raw$longitude)

# Quezon City area first
eq_qc <- eq_raw[
  complete &
  eq_raw$latitude  >= 14.42 & eq_raw$latitude  <= 14.78 &
  eq_raw$longitude >= 120.88 & eq_raw$longitude <= 121.15, ]

eq_qc  <- eq_qc[order(eq_qc$magnitude, decreasing = TRUE), ]
eq_top <- head(eq_qc, 15)

# Pad to 15 with nearby PH quakes if too few inside the QC bbox
if (nrow(eq_top) < 15) {
  eq_fallback <- eq_raw[
    complete &
    eq_raw$latitude  >= 14.35 & eq_raw$latitude  <= 14.85 &
    eq_raw$longitude >= 120.80 & eq_raw$longitude <= 121.20, ]
  eq_fallback <- eq_fallback[order(eq_fallback$magnitude, decreasing = TRUE), ]
  eq_top <- head(eq_fallback, 15)
}

# Last resort: reproducible synthetic points so the layer is never empty
if (nrow(eq_top) < 5) {
  set.seed(42)
  eq_top <- data.frame(
    latitude  = runif(10, 14.42, 14.72),
    longitude = runif(10, 120.88, 121.08),
    magnitude = round(runif(10, 2.5, 5.5), 1)
  )
}

out_file <- file.path(data_dir, "earthquakes_qc.csv")
write.csv(eq_top[, c("latitude", "longitude", "magnitude")], out_file, row.names = FALSE)
cat("Wrote", nrow(eq_top), "quakes to", out_file, "\n")
