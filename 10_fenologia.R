# ============================================================
# 10_fenologia.R
# Metriche fenologiche dalla serie Landsat con phenofit 0.3.9.
# Workflow: check_input -> season_mov -> brks2rfit -> get_pheno
# - serie: mediane NDVI per scena (tutte le stagioni), pesi w = 1
# - smoothing: filtro di Whittaker pesato (wWHIT), lambda da V-curve
# - finestra di fitting estesa di 3 mesi (6 osservazioni con
#   nptperyear = 23) prima e dopo ogni anno
# - stagioni vincolate all'anno solare (calendarYear = TRUE)
# - SOS/EOS con soglia relativa al 50% dell'ampiezza (TRS 0.5),
#   LOS = EOS - SOS; trend con Mann-Kendall e Sen
# Test di robustezza: diradamento casuale degli anni piu' densi a
# 7 scene/anno (densita' tipica degli anni '80-'90).
# Input : output/landsat_per_scena.csv (script 05)
# Output: output/fenologia.csv, output/fenologia_trend.csv,
#         output/fenologia_diradamento.csv
# ============================================================

source("R/00_config.R")
library(phenofit)
library(trend)

serie <- fread(file.path(OUT_DIR, "landsat_per_scena.csv"))
serie <- serie[!is.na(ndvi) & !duplicated(data)][order(data)]

OPZ <- list(rFUN = "smooth_wWHIT", wFUN = "wTSM", lambda = NULL,
            maxExtendMonth = 3, wmin = 0.2, r_min = 0.05, ypeak_min = 0.05,
            calendarYear = TRUE)

fenologia <- function(d) {
  input <- check_input(t = as.Date(d$data), y = d$ndvi, w = rep(1, nrow(d)),
                       nptperyear = 23, maxgap = 23 / 4, wmin = 0.2)
  brks  <- season_mov(input, OPZ)
  ph    <- as.data.table(get_pheno(brks2rfit(brks), TRS = 0.5, IsPlot = FALSE)$doy)
  ph[, .(anno = as.integer(substr(flag, 1, 4)),
         sos = TRS5.sos, eos = TRS5.eos, los = TRS5.eos - TRS5.sos)]
}

trend_fenologia <- function(ph) {
  rbindlist(lapply(c("sos", "eos", "los"), function(v) {
    x <- na.omit(ph[order(anno)][[v]])
    mk <- mk.test(x); s <- sens.slope(x)
    data.table(metrica = toupper(v), n = length(x), tau = unname(mk$estimates["tau"]),
               p = mk$p.value, sen_gg_anno = unname(s$estimates))
  }))
}

ph <- fenologia(serie)
fwrite(ph, file.path(OUT_DIR, "fenologia.csv"))
tr <- trend_fenologia(ph)
fwrite(tr, file.path(OUT_DIR, "fenologia_trend.csv"))
cat("Stagioni identificate:", nrow(ph), "\n"); print(tr, digits = 3)

# --- Test di diradamento -----------------------------------------
set.seed(42)
N_DIRADA <- 7
N_REPLICHE <- 30
rep_tab <- rbindlist(lapply(seq_len(N_REPLICHE), function(k) {
  idx <- serie[, .I[if (.N > N_DIRADA) sort(sample(.N, N_DIRADA)) else seq_len(.N)], by = anno]$V1
  cbind(replica = k, trend_fenologia(fenologia(serie[idx])))
}))
riep <- rep_tab[, .(tau_mediano = median(tau), sen_mediano = median(sen_gg_anno),
                    perc_repliche_sig = 100 * mean(p < ALPHA)), by = metrica]
fwrite(riep, file.path(OUT_DIR, "fenologia_diradamento.csv"))
cat("\nDiradamento a", N_DIRADA, "scene/anno,", N_REPLICHE, "repliche:\n"); print(riep, digits = 3)
