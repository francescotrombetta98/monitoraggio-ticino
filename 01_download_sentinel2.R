# ============================================================
# 01_download_sentinel2.R
# Download delle bande B04, B08 (10 m) e SCL (20 m) dei prodotti
# Sentinel-2 L2A dal Copernicus Data Space Ecosystem (OData API).
# Tile T32TMR, orbita R065, copertura nuvolosa <= 10%, 2016-2025.
# Input : AOI_TICINO.shp
# Output: Sentinel_2/T32TMR/Level2/<anno>/<prodotto>/*.jp2
# ============================================================

source("R/00_config.R")
library(httr)
library(jsonlite)
library(xml2)

URL_ODATA <- "https://catalogue.dataspace.copernicus.eu/odata/v1"
URL_TOKEN <- "https://identity.dataspace.copernicus.eu/auth/realms/CDSE/protocol/openid-connect/token"

get_token <- function() {
  r <- POST(URL_TOKEN, encode = "form",
            body = list(client_id = "cdse-public", grant_type = "password",
                        username = credenziale("CDSE_USER"),
                        password = credenziale("CDSE_PASS")))
  fromJSON(content(r, "text", encoding = "UTF-8"))$access_token
}

# --- AOI come poligono WKT (bounding box in WGS84) ------------
bb <- st_bbox(st_transform(st_read(SHP_AOI, quiet = TRUE), 4326))
wkt <- sprintf("POLYGON((%f %f,%f %f,%f %f,%f %f,%f %f))",
               bb$xmin, bb$ymin, bb$xmax, bb$ymin, bb$xmax, bb$ymax,
               bb$xmin, bb$ymax, bb$xmin, bb$ymin)

cerca_prodotti <- function(anno) {
  filtro <- paste0(
    "Collection/Name eq 'SENTINEL-2'",
    " and Attributes/OData.CSC.StringAttribute/any(att:att/Name eq 'productType'",
    " and att/OData.CSC.StringAttribute/Value eq 'S2MSI2A')",
    " and Attributes/OData.CSC.DoubleAttribute/any(att:att/Name eq 'cloudCover'",
    " and att/OData.CSC.DoubleAttribute/Value le ", MAX_CLOUD_SCENA, ")",
    " and OData.CSC.Intersects(area=geography'SRID=4326;", wkt, "')",
    " and ContentDate/Start gt ", anno, "-01-01T00:00:00.000Z",
    " and ContentDate/Start lt ", anno, "-12-31T23:59:59.999Z")
  r <- GET(paste0(URL_ODATA, "/Products?$top=500&$filter=", URLencode(filtro, reserved = TRUE)))
  res <- as.data.frame(fromJSON(content(r, "text", encoding = "UTF-8"))$value)
  if (nrow(res) == 0) return(res)
  res <- res[res$Online, ]
  # Nome prodotto: S2A_MSIL2A_AAAAMMGGT..._N0500_R065_T32TMR_...
  res[grepl(paste0("_", S2_ORBITA, "_"), res$Name) & grepl(paste0("_", S2_TILE, "_"), res$Name), ]
}

# Scarica un nodo del prodotto seguendo il redirect
scarica_nodo <- function(url, dest, token) {
  h  <- add_headers(Authorization = paste("Bearer", token))
  r1 <- GET(url, h, config(followlocation = FALSE))
  loc <- r1$headers$location
  if (is.null(loc)) return(FALSE)
  r2 <- GET(loc, h, write_disk(dest, overwrite = TRUE))
  status_code(r2) == 200
}

token <- get_token(); t_token <- Sys.time()

for (anno in S2_ANNI) {
  prodotti <- cerca_prodotti(anno)
  message("Anno ", anno, ": ", nrow(prodotti), " prodotti")
  dir_anno <- file.path(S2_DIR, S2_TILE, "Level2", anno)

  for (i in seq_len(nrow(prodotti))) {
    # Il token CDSE scade dopo 10 minuti
    if (difftime(Sys.time(), t_token, units = "mins") > 8) {
      token <- get_token(); t_token <- Sys.time()
    }
    id   <- prodotti$Id[i]
    nome <- prodotti$Name[i]
    dir_img <- file.path(dir_anno, nome)
    dir.create(dir_img, recursive = TRUE, showWarnings = FALSE)
    if (length(list.files(dir_img, "\\.jp2$")) >= 3) next

    base <- paste0(URL_ODATA, "/Products(", id, ")/Nodes(", nome, ")")
    mtd  <- file.path(dir_img, "MTD_MSIL2A.xml")
    if (!scarica_nodo(paste0(base, "/Nodes(MTD_MSIL2A.xml)/$value"), mtd, token)) {
      message("  MTD non disponibile: ", nome); next
    }
    bande <- xml_text(xml_find_all(read_xml(mtd), ".//IMAGE_FILE"))
    data_img <- substr(nome, 12, 19)
    sensore  <- substr(nome, 1, 3)

    for (b in c("B04_10m", "B08_10m", "SCL_20m")) {
      path <- bande[grepl(b, bande)][1]
      if (is.na(path)) { message("  banda assente: ", b); next }
      url  <- paste0(base, paste0("/Nodes(", strsplit(paste0(path, ".jp2"), "/")[[1]], ")", collapse = ""), "/$value")
      dest <- file.path(dir_img, paste0(data_img, "_", sensore, "_", b, ".jp2"))
      if (!file.exists(dest)) scarica_nodo(url, dest, token)
    }
    message("  ", i, "/", nrow(prodotti), " ", data_img, " ok")
  }
}
