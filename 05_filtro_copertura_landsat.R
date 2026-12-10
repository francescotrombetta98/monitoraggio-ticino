# ============================================================
# 05_filtro_copertura_landsat.R
# Filtro di copertura: scartate le scene con meno del 70% di
# pixel validi entro il perimetro del Parco.
# Per le scene trattenute calcola la mediana NDVI ed EVI dei
# pixel validi entro il Parco (una riga per scena).
# Output: output/log_copertura_landsat.csv
#         output/landsat_per_scena.csv  (data, anno, mese, ndvi, evi)
# ============================================================

source("R/00_config.R")

parco <- leggi_parco()

f_ndvi <- list.files(file.path(L_DIR, "output_NDVI"), "\\.tif$", recursive = TRUE, full.names = TRUE)
n_parco <- pixel_parco(f_ndvi[1], parco)
message("Pixel del Parco (30 m): ", n_parco)

righe <- lapply(f_ndvi, function(f) {
  r <- su_parco(rast(f), parco)
  v <- values(r, na.rm = TRUE)
  f_evi <- sub("output_NDVI", "output_EVI", sub("NDVI_", "EVI_", f))
  e <- if (file.exists(f_evi)) values(su_parco(rast(f_evi), parco), na.rm = TRUE) else NA
  data.table(scena = basename(f), data = data_da_nome(f),
             perc_valida = 100 * length(v) / n_parco,
             ndvi = if (length(v)) median(v) else NA_real_,
             evi  = if (length(e) && !all(is.na(e))) median(e, na.rm = TRUE) else NA_real_)
})
log <- rbindlist(righe)
log[, `:=`(anno = year(data), mese = month(data),
           esito = fifelse(perc_valida >= SOGLIA_COPERTURA, "TENUTA", "SCARTATA"))]
fwrite(log, file.path(OUT_DIR, "log_copertura_landsat.csv"))

serie <- log[esito == "TENUTA", .(data, anno, mese, ndvi, evi)][order(data)]
fwrite(serie, file.path(OUT_DIR, "landsat_per_scena.csv"))

cat("Scene elaborate:            ", nrow(log), "\n")
cat("Scene con copertura >=", SOGLIA_COPERTURA, "%: ", nrow(serie), "\n")
cat("di cui in stagione (mar-ott):", serie[mese %in% MESI_VEG, .N], "\n")
cat("Anni coperti:               ", uniqueN(serie$anno), "\n")
