# ============================================================
# 03_download_landsat.R
# Download delle bande Landsat Collection 2 Level-2 (Surface Reflectance)
# per Path 194 / Row 028, 1984-2025, copertura nuvolosa <= 10%.
# Ricerca: STAC USGS LandsatLook. Download: API USGS M2M.
# Bande scaricate per sensore:
#   TM/ETM+ (L4, L5, L7): B1 blu, B3 rosso, B4 NIR, QA_PIXEL
#   OLI/OLI-2 (L8, L9)  : B2 blu, B4 rosso, B5 NIR, QA_PIXEL
# Output: Landsat/Level2/<anno>/<AAAAMMGG>_<LANDSAT_n>/*.TIF
# ============================================================

source("R/00_config.R")
library(rstac)
library(httr)
library(jsonlite)

M2M <- "https://m2m.cr.usgs.gov/api/api/json/stable/"

m2m_post <- function(endpoint, body, token = NULL) {
  h <- add_headers("Content-Type" = "application/json")
  if (!is.null(token)) h <- add_headers("Content-Type" = "application/json", "X-Auth-Token" = token)
  r <- POST(paste0(M2M, endpoint), h, body = toJSON(body, auto_unbox = TRUE))
  fromJSON(content(r, "text", encoding = "UTF-8"))$data
}

login <- function() m2m_post("login-token", list(username = credenziale("USGS_USER"),
                                                 token    = credenziale("USGS_TOKEN")))

bande_sensore <- function(platform) {
  if (grepl("LANDSAT_[457]", platform)) c(blue = "B1", red = "B3", nir = "B4")
  else if (grepl("LANDSAT_[89]", platform)) c(blue = "B2", red = "B4", nir = "B5")
  else NULL
}

# --- Ricerca scene --------------------------------------------
bbox <- as.numeric(st_bbox(st_transform(st_read(SHP_AOI, quiet = TRUE), 4326)))
items <- stac("https://landsatlook.usgs.gov/stac-server") |>
  stac_search(collections = "landsat-c2l2-sr", bbox = bbox,
              datetime = sprintf("%d-01-01T00:00:00Z/%d-12-31T23:59:59Z",
                                 min(L_ANNI), max(L_ANNI)),
              limit = 1000) |>
  post_request() |>
  items_fetch()

scene <- Filter(function(it) {
  p <- it$properties
  isTRUE(as.integer(p$`landsat:wrs_path`) == L_PATH) &&
    isTRUE(as.integer(p$`landsat:wrs_row`) == L_ROW) &&
    !is.null(p$`eo:cloud_cover`) && p$`eo:cloud_cover` <= MAX_CLOUD_SCENA
}, items$features)
message("Scene trovate: ", length(scene))

# --- Download --------------------------------------------------
token <- login()

for (i in seq_along(scene)) {
  if (i %% 50 == 0) token <- login()   # rinnovo sessione M2M
  it       <- scene[[i]]
  platform <- it$properties$platform
  b        <- bande_sensore(platform)
  if (is.null(b)) next

  data_img <- gsub("-", "", substr(it$properties$datetime, 1, 10))
  dir_img  <- file.path(L_DIR, "Level2", substr(data_img, 1, 4),
                        paste0(data_img, "_", toupper(gsub("-", "_", platform))))
  dir.create(dir_img, recursive = TRUE, showWarnings = FALSE)
  if (length(list.files(dir_img, "\\.TIF$")) >= 4) next

  id <- sub("_SR$", "", it$id)
  entity <- c(paste0("L2SR_", id, "_SR_", b, "_TIF"), paste0("L2SR_", id, "_QA_PIXEL_TIF"))

  tryCatch({
    opt <- m2m_post("download-options",
                    list(datasetName = "landsat_band_files_c2_l2", entityIds = as.list(entity)),
                    token)
    opt <- opt[opt$available & opt$entityId %in% entity, ]
    req <- m2m_post("download-request",
                    list(label = paste0("dl_", data_img),
                         downloads = lapply(seq_len(nrow(opt)), function(k)
                           list(entityId = opt$entityId[k], productId = opt$id[k]))),
                    token)
    dl <- req$availableDownloads
    for (k in seq_len(nrow(dl))) {
      dest <- file.path(dir_img, basename(strsplit(dl$url[k], "\\?")[[1]][1]))
      if (!file.exists(dest)) GET(dl$url[k], write_disk(dest, overwrite = TRUE))
    }
    message(i, "/", length(scene), " ", data_img, " ", platform, " ok")
  }, error = function(e) message(i, " errore: ", conditionMessage(e)))
}
