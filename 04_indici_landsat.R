# ============================================================
# 04_indici_landsat.R
# Calcolo NDVI ed EVI dalle scene Landsat C2 L2.
# - maschera QA_PIXEL: fill, nuvole (incluse dilated cloud e cirrus
#   per OLI), ombre di nuvole, neve
# - riflettanza: DN * 0.0000275 - 0.2 (fattori Collection 2)
# - NDVI = (NIR - Red) / (NIR + Red)
# - EVI  = 2.5 * (NIR - Red) / (NIR + 6 Red - 7.5 Blue + 1)
# Output: Landsat/output_NDVI/<anno>/NDVI_<data>_<sensore>.tif
#         Landsat/output_EVI/<anno>/EVI_<data>_<sensore>.tif
# ============================================================

source("R/00_config.R")

aoi <- vect(st_read(SHP_AOI, quiet = TRUE))

# Bit QA_PIXEL (Collection 2): 0 fill, 1 dilated cloud, 2 cirrus, 3 cloud,
# 4 cloud shadow, 5 snow
maschera_qa <- function(qa, platform) {
  bit <- c(0, 1, 3, 4, 5)
  if (grepl("LANDSAT_[89]", platform)) bit <- c(bit, 2)
  flag <- sum(2^bit)
  v <- values(qa)
  values(qa) <- ifelse(bitwAnd(as.integer(v), flag) > 0, NA, 1)
  qa
}

file_banda <- function(dir_img, banda) list.files(dir_img, paste0("_", banda, "\\.TIF$"), full.names = TRUE)[1]

for (dir_anno in list.dirs(file.path(L_DIR, "Level2"), recursive = FALSE)) {
  anno <- basename(dir_anno)
  out_ndvi <- file.path(L_DIR, "output_NDVI", anno)
  out_evi  <- file.path(L_DIR, "output_EVI", anno)
  dir.create(out_ndvi, recursive = TRUE, showWarnings = FALSE)
  dir.create(out_evi,  recursive = TRUE, showWarnings = FALSE)

  for (dir_img in list.dirs(dir_anno, recursive = FALSE)) {
    scena    <- basename(dir_img)              # AAAAMMGG_LANDSAT_n
    data_img <- substr(scena, 1, 8)
    platform <- sub("^[0-9]+_", "", scena)
    f_ndvi <- file.path(out_ndvi, paste0("NDVI_", scena, ".tif"))
    f_evi  <- file.path(out_evi,  paste0("EVI_",  scena, ".tif"))
    if (file.exists(f_ndvi) && file.exists(f_evi)) next

    if (grepl("LANDSAT_[457]", platform)) b <- c(blue = "SR_B1", red = "SR_B3", nir = "SR_B4")
    else                                   b <- c(blue = "SR_B2", red = "SR_B4", nir = "SR_B5")
    f <- c(sapply(b, function(x) file_banda(dir_img, x)), qa = file_banda(dir_img, "QA_PIXEL"))
    if (any(is.na(f))) { message(scena, ": bande mancanti"); next }

    tryCatch({
      a  <- project(aoi, crs(rast(f["qa"])))
      st <- mask(crop(rast(f), a), a)
      names(st) <- c("blue", "red", "nir", "qa")
      m  <- maschera_qa(st[["qa"]], platform)

      rifl <- mask(st[[c("blue", "red", "nir")]] * 0.0000275 - 0.2, m)
      rifl <- ifel(rifl < 0 | rifl > 1, NA, rifl)

      ndvi <- (rifl$nir - rifl$red) / (rifl$nir + rifl$red)
      evi  <- 2.5 * (rifl$nir - rifl$red) / (rifl$nir + 6 * rifl$red - 7.5 * rifl$blue + 1)
      ndvi <- ifel(abs(ndvi) > 1, NA, ndvi)
      evi  <- ifel(abs(evi)  > 1, NA, evi)

      writeRaster(ndvi, f_ndvi, datatype = "FLT4S", overwrite = TRUE)
      writeRaster(evi,  f_evi,  datatype = "FLT4S", overwrite = TRUE)
      message(scena, ": ok")
    }, error = function(e) message(scena, ": errore ", conditionMessage(e)))
  }
}
