# ============================================================
# 09_uso_suolo_tipologie_forestali.R
# Incrocio dei trend pixel-wise con la Land Cover Piemonte 2023
# (LCP, livello 1) e con la Carta Forestale regionale 2025 (CF_25).
# Le carte vettoriali sono rasterizzate sulla griglia Landsat (30 m).
# Per ogni classe:
#   - composizione: % dei pixel della classe sul totale
#   - % pixel a trend significativo positivo e negativo (sul totale
#     della classe)
#   - Sen slope medio sui pixel significativi (p < 0.05); escluse le
#     tipologie forestali con superficie < 1 ha
# Input : output/MK_pixelwise.tif (script 08)
# Output: output/stat_LCP.csv, output/stat_CF25.csv
# ============================================================

source("R/00_config.R")

mk    <- rast(file.path(OUT_DIR, "MK_pixelwise.tif"))
parco <- project(leggi_parco(), crs(mk))
ha_pixel <- prod(res(mk)) / 10000          # 0.09 ha a 30 m

statistiche <- function(shp, campo) {
  v <- project(vect(st_read(shp, quiet = TRUE)), crs(mk))
  v <- crop(v, parco)
  nomi <- sort(unique(v[[campo]][, 1]))
  v$id_classe <- match(v[[campo]][, 1], nomi)
  classi <- rasterize(v, mk, field = "id_classe")
  d <- na.omit(data.table(id = values(classi)[, 1], as.data.table(values(mk))))
  d[, classe := nomi[id]]
  st <- d[, .(n_pixel = .N,
              ha      = .N * ha_pixel,
              perc_pos = 100 * mean(pvalue < ALPHA & sen_slope > 0),
              perc_neg = 100 * mean(pvalue < ALPHA & sen_slope < 0),
              sen_sig_e3 = 1000 * mean(sen_slope[pvalue < ALPHA])),
          by = classe]
  st[, composizione := 100 * n_pixel / sum(n_pixel)]
  st[, perc_non_sig := 100 - perc_pos - perc_neg]
  st[order(-n_pixel)]
}

# --- Land Cover Piemonte 2023, livello 1 ------------------------
lcp <- statistiche(SHP_LCP, "clc_1liv_d")
fwrite(lcp, file.path(OUT_DIR, "stat_LCP.csv"))
print(lcp[, .(classe, composizione, perc_pos, perc_neg)], digits = 3)

# --- Carta Forestale 2025 ---------------------------------------
cf <- statistiche(SHP_CF25, "lc_tipi_fo")
cf[ha < 1, sen_sig_e3 := NA]              # classi < 1 ha escluse dal Sen slope
fwrite(cf, file.path(OUT_DIR, "stat_CF25.csv"))
print(cf[, .(classe, ha, composizione, perc_pos, perc_neg, sen_sig_e3)], digits = 3)
