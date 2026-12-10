# ============================================================
# 07_trend_landsat.R
# Trend NDVI ed EVI Landsat 1984-2025 a scala di Parco.
# Metriche annuali sulla stagione vegetativa (marzo-ottobre),
# calcolate sulle mediane per scena:
#   mediana, integrale (somma delle scene), 90 percentile
# Test di Mann-Kendall e pendenza di Sen (trend::mk.test, sens.slope).
# Autocorrelazione lag-1 (ACF) sulla mediana NDVI e, se significativa,
# correzione di varianza di Hamed e Rao (modifiedmk::mmkh).
# Input : output/landsat_per_scena.csv (script 05)
# Output: output/landsat_metriche_annuali.csv, output/landsat_trend.csv
# ============================================================

source("R/00_config.R")
library(trend)
library(modifiedmk)

serie <- fread(file.path(OUT_DIR, "landsat_per_scena.csv"))
veg   <- serie[mese %in% MESI_VEG]

metriche <- veg[, .(n_scene        = .N,
                    ndvi_mediana   = median(ndvi, na.rm = TRUE),
                    ndvi_integrale = sum(ndvi, na.rm = TRUE),
                    ndvi_p90       = quantile(ndvi, 0.90, na.rm = TRUE),
                    evi_mediana    = median(evi, na.rm = TRUE),
                    evi_integrale  = sum(evi, na.rm = TRUE),
                    evi_p90        = quantile(evi, 0.90, na.rm = TRUE)),
                by = anno][order(anno)]
fwrite(metriche, file.path(OUT_DIR, "landsat_metriche_annuali.csv"))
cat("Scene in stagione:", nrow(veg), "| anni:", nrow(metriche), "\n\n")

# --- Mann-Kendall e Sen su tutte le metriche -------------------
vars <- c("ndvi_mediana", "ndvi_integrale", "ndvi_p90",
          "evi_mediana",  "evi_integrale",  "evi_p90")
trend_tab <- rbindlist(lapply(vars, function(v) {
  x <- metriche[[v]][!is.na(metriche[[v]])]
  mk <- mk.test(x); s <- sens.slope(x)
  data.table(metrica = v, n = length(x), tau = unname(mk$estimates["tau"]),
             p = mk$p.value, sen = unname(s$estimates))
}))
trend_tab[, significativo := p < ALPHA]
print(trend_tab, digits = 4)

# --- Autocorrelazione lag-1 e correzione di Hamed e Rao --------
x  <- metriche$ndvi_mediana
r1 <- acf(x, plot = FALSE)$acf[2]
soglia <- qnorm(1 - ALPHA / 2) / sqrt(length(x))
cat(sprintf("\nACF lag-1 NDVI mediana: r = %.3f (soglia +/- %.3f)\n", r1, soglia))

if (abs(r1) > soglia) {
  hr <- mmkh(x, ci = 0.95)
  cat(sprintf("Hamed e Rao: Z corretto = %.2f  p = %.2e  (tau = %.3f)\n",
              hr["Corrected Zc"], hr["new P-value"], hr["Tau"]))
  trend_tab[metrica == "ndvi_mediana", `:=`(Z_hamed_rao = hr["Corrected Zc"],
                                            p_hamed_rao = hr["new P-value"])]
}

fwrite(trend_tab, file.path(OUT_DIR, "landsat_trend.csv"))
