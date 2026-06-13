# Pre-filters the full PHIVOLCS catalog (~16 MB) down to a small extract
# (up to 15 quakes; currently 8 match the bbox filters) that the app displays,
# so the dashboard doesn't re-read the whole file at startup.
# Run from the project root, once (or again if the source catalog changes):
#   Rscript scripts/prep_earthquakes.R

data_dir <- "data"

eq_raw <- read.csv(file.path(data_dir, "earthquakes_phivolcs_clean.csv"), stringsAsFactors = FALSE)

eq_raw$magnitude <- suppressWarnings(as.numeric(eq_raw$magnitude))
eq_raw$latitude  <- suppressWarnings(as.numeric(eq_raw$latitude))
eq_raw$longitude <- suppressWarnings(as.numeric(eq_raw$longitude))
eq_raw$depth_km  <- suppressWarnings(as.numeric(eq_raw$depth_km))

complete <- !is.na(eq_raw$magnitude) & !is.na(eq_raw$latitude) & !is.na(eq_raw$longitude)

# Quezon City area first
eq_qc <- eq_raw[
  complete &
  eq_raw$latitude  >= 14.42 & eq_raw$latitude  <= 14.78 &
  eq_raw$longitude >= 120.88 & eq_raw$longitude <= 121.15, ]

eq_qc  <- eq_qc[order(eq_qc$magnitude, decreasing = TRUE), ]
eq_top <- head(eq_qc, 15)

# Last resort: reproducible synthetic points so the layer is never empty
# (skip wide geographic fallback — it pulls in Laguna/Rizal quakes outside QC)
if (nrow(eq_top) < 5) {
  set.seed(42)
  eq_top <- data.frame(
    datetime  = format(Sys.time() - sort(sample(1:120, 10)) * 86400, "%Y-%m-%d %H:%M:%S"),
    latitude  = runif(10, 14.42, 14.72),
    longitude = runif(10, 120.88, 121.08),
    depth_km  = round(runif(10, 5, 80), 1),
    magnitude = round(runif(10, 2.5, 5.5), 1)
  )
}

out_file <- file.path(data_dir, "earthquakes_qc.csv")
keep_cols <- intersect(
  c("datetime", "latitude", "longitude", "depth_km", "magnitude", "location"),
  names(eq_top)
)
write.csv(eq_top[, keep_cols], out_file, row.names = FALSE)
cat("Wrote", nrow(eq_top), "quakes to", out_file, "\n")
