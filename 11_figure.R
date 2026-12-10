# ============================================================
# 11_figure.R
# Figure della tesi a partire dagli output degli script 05-10.
#   Fig. 4  scene per anno in stagione vegetativa, Landsat e Sentinel-2
#   Fig. 5  trend NDVI ed EVI Landsat (mediana, integrale, 90 percentile)
#   Fig. 6  composizione dei pixel forestali per tipologia (CF_25)
#   Fig. 7  classi di trend per tipologia forestale
#   Fig. 8  Sen slope medio per tipologia forestale
#   Fig. 9  heatmap dell'NDVI mediano mensile Landsat
#   Fig. 10 trend di SOS, EOS e LOS
#   Carta 2 Sen slope e tau di Kendall pixel-wise
# ============================================================

source("R/00_config.R")
library(ggplot2)
library(patchwork)
library(tidyterra)
library(ggspatial)
library(trend)

salva <- function(p, nome, w = 9, h = 5) ggsave(file.path(FIG_DIR, nome), p, width = w, height = h, dpi = 300)
tema  <- theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank())

landsat <- fread(file.path(OUT_DIR, "landsat_per_scena.csv"))
s2      <- fread(file.path(OUT_DIR, "s2_per_scena.csv"))
metr    <- fread(file.path(OUT_DIR, "landsat_metriche_annuali.csv"))
cf      <- fread(file.path(OUT_DIR, "stat_CF25.csv"))[ha >= 1]
feno    <- fread(file.path(OUT_DIR, "fenologia.csv"))

# --- Fig. 4 -------------------------------------------------------
conta <- rbind(landsat[mese %in% MESI_VEG, .(n = .N, sensore = "Landsat"), by = anno],
               s2[mese %in% MESI_VEG, .(n = .N, sensore = "Sentinel-2"), by = anno])
p4 <- ggplot(conta, aes(anno, n, colour = sensore)) + geom_line() + geom_point(size = 1.6) +
  scale_colour_manual(values = c(Landsat = "#2166AC", `Sentinel-2` = "#D6604D"), name = NULL) +
  labs(x = NULL, y = "Scene (marzo-ottobre)") + tema + theme(legend.position = "top")
salva(p4, "fig04_scene_per_anno.png")

# --- Fig. 5 -------------------------------------------------------
pannello_trend <- function(v, titolo, colore) {
  d <- metr[!is.na(get(v))]; mk <- mk.test(d[[v]])
  ggplot(d, aes(anno, .data[[v]])) + geom_line(colour = colore, alpha = .5) +
    geom_point(colour = colore, size = 1.4) +
    geom_smooth(method = "lm", se = FALSE, linetype = 2, colour = "grey30", linewidth = .6) +
    labs(title = titolo, subtitle = sprintf("tau = %+.3f   p = %.2g", mk$estimates["tau"], mk$p.value),
         x = NULL, y = NULL) + tema
}
p5 <- (pannello_trend("ndvi_mediana", "NDVI mediana", "#1B7837") | pannello_trend("evi_mediana", "EVI mediana", "#2166AC")) /
      (pannello_trend("ndvi_integrale", "NDVI integrale", "#1B7837") | pannello_trend("evi_integrale", "EVI integrale", "#2166AC")) /
      (pannello_trend("ndvi_p90", "NDVI 90 percentile", "#1B7837") | pannello_trend("evi_p90", "EVI 90 percentile", "#2166AC"))
salva(p5, "fig05_trend_ndvi_evi.png", w = 9, h = 10)

# --- Fig. 6 -------------------------------------------------------
p6 <- ggplot(cf, aes(reorder(classe, composizione), composizione)) +
  geom_col(fill = "#5A8F5A", width = .7) +
  geom_text(aes(label = sprintf("%.1f%%", composizione)), hjust = -.15, size = 3) +
  coord_flip() + scale_y_continuous(expand = expansion(c(0, .12))) +
  labs(x = NULL, y = "% dei pixel forestali") + tema
salva(p6, "fig06_composizione_CF25.png")

# --- Fig. 7 -------------------------------------------------------
lungo <- melt(cf[, .(classe, perc_pos, perc_non_sig, perc_neg)], id.vars = "classe",
              variable.name = "trend", value.name = "perc")
lungo[, trend := factor(trend, levels = c("perc_pos", "perc_non_sig", "perc_neg"),
                        labels = c("Significativo positivo", "Non significativo", "Significativo negativo"))]
lungo[, classe := factor(classe, levels = cf[order(perc_pos), classe])]
p7 <- ggplot(lungo, aes(classe, perc, fill = trend)) + geom_col(width = .72) + coord_flip() +
  scale_fill_manual(values = c("#1BAF7A", "#C3C2B7", "#E34948"), name = NULL) +
  labs(x = NULL, y = "% pixel") + tema + theme(legend.position = "top")
salva(p7, "fig07_trend_CF25.png")

# --- Fig. 8 -------------------------------------------------------
p8 <- ggplot(cf, aes(reorder(classe, -sen_sig_e3), sen_sig_e3)) +
  geom_col(fill = "#C1440E", width = .7) +
  geom_text(aes(label = sprintf("%.2f", sen_sig_e3)), vjust = -.5, size = 3) +
  scale_x_discrete(labels = function(x) stringr::str_wrap(x, 14)) +
  labs(x = NULL, y = expression(paste("Sen slope (", 10^-3, " NDVI/anno)"))) +
  tema + theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 8))
salva(p8, "fig08_senslope_CF25.png")

# --- Fig. 9 -------------------------------------------------------
mens <- landsat[mese %in% MESI_VEG, .(ndvi = median(ndvi, na.rm = TRUE)), by = .(anno, mese)]
mens[, mese_f := factor(month.abb[mese], levels = month.abb[MESI_VEG])]
p9 <- ggplot(mens, aes(mese_f, anno, fill = ndvi)) + geom_tile(colour = "white", linewidth = .4) +
  scale_fill_viridis_c(name = "NDVI") + scale_y_reverse(breaks = seq(1985, 2025, 5), expand = c(0, 0)) +
  scale_x_discrete(position = "top", expand = c(0, 0)) + labs(x = NULL, y = NULL) +
  tema + theme(panel.grid = element_blank())
salva(p9, "fig09_heatmap_ndvi_mensile.png", w = 6, h = 9)

# --- Fig. 10 ------------------------------------------------------
pannello_feno <- function(v, titolo, colore, ylab) {
  d <- feno[!is.na(get(v))]; mk <- mk.test(d[order(anno)][[v]]); s <- sens.slope(d[order(anno)][[v]])
  ggplot(d, aes(anno, .data[[v]])) + geom_point(colour = colore, alpha = .7) +
    geom_abline(intercept = median(d[[v]]) - s$estimates * median(d$anno), slope = s$estimates, colour = colore) +
    labs(title = titolo, subtitle = sprintf("tau = %+.3f   p = %.2g   Sen = %+.2f gg/anno",
                                            mk$estimates["tau"], mk$p.value, s$estimates),
         x = NULL, y = ylab) + tema
}
p10 <- pannello_feno("sos", "a) SOS - inizio stagione", "#2166AC", "Giorno dell'anno") /
       pannello_feno("eos", "b) EOS - fine stagione", "#D6604D", "Giorno dell'anno") /
       pannello_feno("los", "c) LOS - durata", "#1B7837", "Giorni")
salva(p10, "fig10_fenologia.png", w = 7, h = 9)

# --- Carta 2 ------------------------------------------------------
# Pixel non significativi in grigio: si vede il perimetro del Parco sotto
mk    <- rast(file.path(OUT_DIR, "MK_pixelwise.tif"))
sig   <- mask(mk, mk$pvalue < ALPHA, maskvalues = FALSE)
parco <- project(leggi_parco(), crs(mk))
mappa <- function(lyr, titolo, nome_leg) {
  ggplot() + geom_spatvector(data = parco, fill = "grey80", colour = NA) +
    geom_spatraster(data = sig[[lyr]]) +
    scale_fill_gradient2(low = "#B2182B", mid = "#F7F7F7", high = "#1B7837",
                         na.value = NA, name = nome_leg) +
    annotation_scale(location = "bl") +
    annotation_north_arrow(location = "tr", style = north_arrow_minimal()) +
    labs(title = titolo) + theme_void()
}
c2 <- mappa("sen_slope", "a) Sen slope (NDVI/anno)", "Sen") | mappa("tau", "b) tau di Kendall", "tau")
salva(c2, "carta02_trend_pixelwise.png", w = 10, h = 8)
