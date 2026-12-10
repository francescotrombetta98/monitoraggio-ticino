# ============================================================
# 12_webgis_png_ndvi.R
# Esporta in PNG con trasparenza le scene NDVI Sentinel-2 2025,
# ritagliate sul Parco, per l'animazione stagionale del WebGIS
# (Leaflet ImageOverlay). Scala colori fissa NDVI 0-0.8.
# Input : raster NDVI ritagliati e riproiettati in EPSG:3857
# Output: ndvi_AAAAMMGG.png
# ============================================================

source("R/00_config.R")
library(png)

DIR_IN  <- file.path(BASE_DIR, "webgis", "ndvi_2025_3857")
DIR_OUT <- file.path(BASE_DIR, "webgis", "ndvi_2025_png")
dir.create(DIR_OUT, recursive = TRUE, showWarnings = FALSE)

pal <- col2rgb(colorRampPalette(c("#a50026", "#f46d43", "#fee08b",
                                  "#d9ef8b", "#66bd63", "#006837"))(100)) / 255

for (f in list.files(DIR_IN, "\\.tif$", full.names = TRUE)) {
  r <- rast(f)
  fatt <- max(1, round(ncol(r) / 900))              # larghezza ~900 px
  if (fatt > 1) r <- aggregate(r, fact = fatt, fun = "mean", na.rm = TRUE)

  v   <- matrix(values(r), nrow = nrow(r), ncol = ncol(r), byrow = TRUE)
  idx <- pmin(pmax(floor(v / 8000 * 99) + 1, 1), 100)   # NDVI x 10000, scala 0-0.8
  na  <- is.na(idx); idx[na] <- 1

  img <- array(0, dim = c(nrow(v), ncol(v), 4))
  for (k in 1:3) img[, , k] <- matrix(pal[k, idx], nrow(v))
  img[, , 4] <- ifelse(na, 0, 1)

  out <- file.path(DIR_OUT, paste0("ndvi_", format(data_da_nome(f), "%Y%m%d"), ".png"))
  writePNG(img, out)
  message(basename(out))
}
