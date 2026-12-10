# ============================================================
# 06_trend_sentinel2.R
# Trend NDVI Sentinel-2 2016-2025.
# 1. per ogni scena: copertura valida e mediana NDVI entro il Parco
# 2. filtro copertura >= 70%
# 3. NDVI mediano annuale = mediana delle scene marzo-ottobre
# 4. test di Mann-Kendall e pendenza di Sen (pacchetto trend)
# Output: output/s2_per_scena.csv, output/s2_trend.csv
# ============================================================

source("R/00_config.R")
library(trend)

parco <- leggi_parco()
f <- unlist(lapply(S2_ANNI, function(a)
  list.files(file.path(S2_DIR, S2_TILE, "Level2", a, "output_NDVI"),
             "^NDVI_10m_\\d{8}.*\\.tif$", full.names = TRUE)))
n_parco <- pixel_parco(f[1], parco)
message("Pixel del Parco (10 m): ", n_parco)

s2 <- rbindlist(lapply(f, function(x) {
  v <- values(su_parco(rast(x), parco), na.rm = TRUE) / 10000
  data.table(data = data_da_nome(x), perc_valida = 100 * length(v) / n_parco,
             ndvi = if (length(v)) median(v) else NA_real_)
}))
s2[, `:=`(anno = year(data), mese = month(data))]
s2 <- s2[perc_valida >= SOGLIA_COPERTURA & !is.na(ndvi)][order(data)]
fwrite(s2, file.path(OUT_DIR, "s2_per_scena.csv"))

veg <- s2[mese %in% MESI_VEG]
annuale <- veg[, .(n_scene = .N, ndvi_mediana = median(ndvi)), by = anno][order(anno)]
print(annuale)

mk  <- mk.test(annuale$ndvi_mediana)
sen <- sens.slope(annuale$ndvi_mediana)
cat(sprintf("\nScene dopo il filtro: %d | in stagione: %d\n", nrow(s2), nrow(veg)))
cat(sprintf("Mann-Kendall: tau = %+.3f  p = %.3f  Sen = %+.5f NDVI/anno\n",
            mk$estimates["tau"], mk$p.value, sen$estimates))

fwrite(data.table(sensore = "Sentinel-2", metrica = "NDVI mediana",
                  tau = mk$estimates["tau"], p = mk$p.value, sen = sen$estimates),
       file.path(OUT_DIR, "s2_trend.csv"))
