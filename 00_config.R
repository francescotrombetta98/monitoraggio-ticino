# ============================================================
# 00_config.R
# Parametri comuni a tutti gli script.
# Monitoraggio satellitare della vegetazione nel Parco Naturale
# del Ticino Piemontese (Sentinel-2 2016-2025, Landsat 1984-2025)
# ============================================================
# Uso: ogni script inizia con source("R/00_config.R").
# Modificare solo BASE_DIR e i percorsi degli shapefile.
#
# Credenziali: NON vanno scritte negli script. Inserirle nel file
# ~/.Renviron (una riga per variabile) e riavviare R:
#   CDSE_USER=...        # Copernicus Data Space Ecosystem
#   CDSE_PASS=...
#   USGS_USER=...        # USGS M2M API
#   USGS_TOKEN=...
# ============================================================

suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(data.table)
})

# --- Percorsi -------------------------------------------------
BASE_DIR   <- "E:/ENEA"

SHP_AOI    <- file.path(BASE_DIR, "SHP", "AOI_TICINO.shp")    # area di ricerca immagini
SHP_PARCO  <- file.path(BASE_DIR, "SHP", "Parco_TICINO.shp")  # perimetro del Parco
SHP_LCP    <- file.path(BASE_DIR, "SHP", "LCP_2023.shp")      # Land Cover Piemonte 2023
SHP_CF25   <- file.path(BASE_DIR, "SHP", "CF_25.shp")         # Carta Forestale regionale 2025

S2_DIR     <- file.path(BASE_DIR, "Sentinel_2")
L_DIR      <- file.path(BASE_DIR, "Landsat")
OUT_DIR    <- file.path(BASE_DIR, "output")
FIG_DIR    <- file.path(BASE_DIR, "figure")
for (d in c(OUT_DIR, FIG_DIR)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

# --- Parametri di analisi (Materiali e Metodi) ------------------
S2_TILE          <- "T32TMR"
S2_ORBITA        <- "R065"
S2_ANNI          <- 2016:2025
L_PATH           <- 194
L_ROW            <- 28
L_ANNI           <- 1984:2025
MAX_CLOUD_SCENA  <- 10      # copertura nuvolosa massima dichiarata sulla scena (%)
SOGLIA_COPERTURA <- 70      # % minima di pixel validi entro il Parco
MESI_VEG         <- 3:10    # stagione vegetativa: marzo-ottobre
ALPHA            <- 0.05    # soglia di significativita'

# --- Funzioni di supporto -------------------------------------
leggi_parco <- function() vect(st_read(SHP_PARCO, quiet = TRUE))

# Data (Date) dal nome file: prima sequenza di 8 cifre AAAAMMGG
data_da_nome <- function(f) {
  as.Date(regmatches(basename(f), regexpr("[0-9]{8}", basename(f))), "%Y%m%d")
}

# Ritaglia e maschera un raster sul perimetro del Parco
su_parco <- function(r, parco) {
  p <- project(parco, crs(r))
  mask(crop(r, p), p)
}

# Numero di pixel del Parco sulla griglia di un raster di riferimento
pixel_parco <- function(r_ref, parco) {
  p <- project(parco, crs(r_ref))
  m <- rasterize(p, crop(rast(r_ref), p), field = 1)
  sum(!is.na(values(m)))
}

credenziale <- function(nome) {
  v <- Sys.getenv(nome)
  if (v == "") stop("Variabile ", nome, " non trovata: aggiungerla a ~/.Renviron")
  v
}
