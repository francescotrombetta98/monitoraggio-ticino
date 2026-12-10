# ============================================================
# 02_ndvi_sentinel2.R
# Calcolo NDVI Sentinel-2 con maschera SCL.
# - SCL ricampionata da 20 a 10 m (nearest neighbour)
# - scena scartata se le classi 2, 3, 6, 7, 8, 9, 10 superano il 70% dell'area
# - trattenuti solo i pixel delle classi 4 (vegetazione) e 5 (non vegetato)
# Classi SCL: 2 pixel scuri/ombre topografiche, 3 ombre di nuvole, 6 acqua,
# 7 non classificati, 8-9 nuvole media/alta probabilita', 10 cirrus sottile.
# Input : Level2/<anno>/<prodotto>/*.jp2
# Output: Level2/<anno>/output_NDVI/NDVI_10m_<data>_<sensore>_L2A_T32TMR.tif
#         (NDVI x 10000, INT2S)
# ============================================================

source("R/00_config.R")

aoi <- st_transform(st_read(SHP_AOI, quiet = TRUE), 32632)

CLASSI_ESCLUSE <- c(2, 3, 6, 7, 8, 9, 10)
CLASSI_VALIDE  <- c(4, 5)

for (anno in S2_ANNI) {
  dir_anno <- file.path(S2_DIR, S2_TILE, "Level2", anno)
  out_dir  <- file.path(dir_anno, "output_NDVI")
  dir.create(out_dir, showWarnings = FALSE)
  prodotti <- list.dirs(dir_anno, recursive = FALSE)
  prodotti <- prodotti[basename(prodotti) != "output_NDVI"]

  for (d in prodotti) {
    f04 <- list.files(d, "B04_10m", full.names = TRUE)
    f08 <- list.files(d, "B08_10m", full.names = TRUE)
    fsc <- list.files(d, "SCL_20m", full.names = TRUE)
    if (!length(f04) || !length(f08) || !length(fsc)) next

    data_img <- substr(basename(f04), 1, 8)
    sensore  <- substr(basename(f04), 10, 12)
    out <- file.path(out_dir, sprintf("NDVI_10m_%s_%s_L2A_%s.tif", data_img, sensore, S2_TILE))
    if (file.exists(out)) next

    b04 <- crop(rast(f04), aoi)
    b08 <- crop(rast(f08), aoi)
    scl <- resample(crop(rast(fsc), aoi), b04, method = "near")

    v <- values(scl)
    perc_esclusa <- 100 * sum(v %in% CLASSI_ESCLUSE) / sum(!is.na(v))
    if (perc_esclusa > 70) {
      message(data_img, ": scartata (", round(perc_esclusa, 1), "% non valido)")
      next
    }

    valido <- scl %in% CLASSI_VALIDE
    red <- mask(b04 / 10000, valido, maskvalues = 0)
    nir <- mask(b08 / 10000, valido, maskvalues = 0)
    ndvi <- clamp((nir - red) / (nir + red), -1, 1) * 10000

    writeRaster(ndvi, out, datatype = "INT2S", overwrite = TRUE)
    message(data_img, ": ok")
  }
}
