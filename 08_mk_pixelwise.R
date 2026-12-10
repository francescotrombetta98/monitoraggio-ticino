# ============================================================
# 08_mk_pixelwise.R
# Mann-Kendall pixel per pixel sulla serie Landsat 1984-2025.
# Per ogni pixel la serie e' quella delle mediane annuali NDVI,
# calcolate sulle scene marzo-ottobre che superano il filtro di
# copertura. Output: raster di tau, p-value e Sen slope (NDVI/anno).
# Input : output/log_copertura_landsat.csv (script 05)
# Output: output/MK_pixelwise.tif (bande: tau, pvalue, sen_slope)
# ============================================================

source("R/00_config.R")
library(trend)

parco <- leggi_parco()
log   <- fread(file.path(OUT_DIR, "log_copertura_landsat.csv"))
buone <- log[esito == "TENUTA" & mese %in% MESI_VEG]
f     <- file.path(L_DIR, "output_NDVI", buone$anno, buone$scena)
cat("Scene usate:", length(f), "\n")

# Mediana annuale per pixel
st <- su_parco(rast(f), parco)
annuale <- tapp(st, index = buone$anno, fun = median, na.rm = TRUE)
writeRaster(annuale, file.path(OUT_DIR, "NDVI_mediana_annuale.tif"), overwrite = TRUE)

mk_pixel <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) < 5) return(c(NA, NA, NA))
  mk <- mk.test(x); s <- sens.slope(x)
  c(mk$estimates["tau"], mk$p.value, s$estimates)
}

mk <- app(annuale, mk_pixel)
names(mk) <- c("tau", "pvalue", "sen_slope")
writeRaster(mk, file.path(OUT_DIR, "MK_pixelwise.tif"), overwrite = TRUE)

# --- Riepilogo --------------------------------------------------
v <- na.omit(as.data.table(values(mk)))
cat(sprintf("Pixel analizzati: %d\n", nrow(v)))
cat(sprintf("Significativi (p < %.2f): %.1f%%\n", ALPHA, 100 * v[pvalue < ALPHA, .N] / nrow(v)))
cat(sprintf("  positivi: %.1f%%\n", 100 * v[pvalue < ALPHA & sen_slope > 0, .N] / nrow(v)))
cat(sprintf("  negativi: %.1f%%\n", 100 * v[pvalue < ALPHA & sen_slope < 0, .N] / nrow(v)))
