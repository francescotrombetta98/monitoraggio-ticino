# Monitoraggio satellitare della vegetazione nel Parco Naturale del Ticino Piemontese

Script R della tesi di Master di II livello in GIScience e Sistemi a Pilotaggio Remoto (Università di Padova, a.a. 2025/2026), svolta in tirocinio presso ENEA:
*Monitoraggio satellitare della vegetazione nel Parco Naturale del Ticino Piemontese: analisi del trend e fenologia tramite serie storiche Sentinel-2 e Landsat.*

Il lavoro analizza la dinamica dell'NDVI e dell'EVI nel Parco con due serie satellitari: Sentinel-2 (2016–2025, 10 m) e Landsat (1984–2025, 30 m). I trend sono valutati con il test di Mann-Kendall e la pendenza di Sen, a scala di Parco e pixel per pixel. Sono poi incrociati con la Land Cover Piemonte 2023 e con la Carta Forestale regionale 2025. Le metriche fenologiche (SOS, EOS, LOS) sono estratte con phenofit.

## Struttura

| Script | Contenuto |
|---|---|
| `00_config.R` | percorsi, parametri comuni, funzioni di supporto |
| `01_download_sentinel2.R` | download B04, B08, SCL da Copernicus Data Space Ecosystem |
| `02_ndvi_sentinel2.R` | NDVI con maschera SCL |
| `03_download_landsat.R` | ricerca STAC e download Landsat C2 L2 via API M2M |
| `04_indici_landsat.R` | NDVI ed EVI con maschera QA_PIXEL |
| `05_filtro_copertura_landsat.R` | filtro di copertura sul Parco, mediane NDVI/EVI per scena |
| `06_trend_sentinel2.R` | trend NDVI Sentinel-2 sulla mediana annuale |
| `07_trend_landsat.R` | metriche annuali, Mann-Kendall, Sen, ACF, correzione di Hamed e Rao |
| `08_mk_pixelwise.R` | Mann-Kendall pixel per pixel (tau, p-value, Sen slope) |
| `09_uso_suolo_tipologie_forestali.R` | trend per classe LCP e per tipologia forestale CF_25 |
| `10_fenologia.R` | SOS, EOS, LOS con phenofit e test di diradamento |
| `11_figure.R` | figure e carta dei trend |
| `12_webgis_png_ndvi.R` | PNG delle scene NDVI 2025 per l'animazione del WebGIS |

Gli script vanno eseguiti in ordine dalla cartella principale del progetto. Gli output intermedi (CSV e raster) finiscono in `output/`, le figure in `figure/`.

## Dati

- Sentinel-2 L2A, tile T32TMR, orbita R065 (Copernicus Data Space Ecosystem)
- Landsat Collection 2 Level-2, Path 194 / Row 028 (USGS)
- Perimetro del Parco, Land Cover Piemonte 2023 e Carta Forestale 2025 (Geoportale Piemonte)

I dati non sono inclusi nel repository.

## Requisiti

R ≥ 4.2 con i pacchetti `terra`, `sf`, `data.table`, `httr`, `jsonlite`, `xml2`, `rstac`, `trend`, `modifiedmk`, `phenofit` (0.3.9), `ggplot2`, `patchwork`, `tidyterra`, `ggspatial`, `png`.

Le credenziali di accesso (Copernicus e USGS) si leggono da variabili d'ambiente. Vanno inserite nel file `~/.Renviron`, che non va mai caricato nel repository:

```
CDSE_USER=...
CDSE_PASS=...
USGS_USER=...
USGS_TOKEN=...
```

## Autore

Francesco Trombetta — [francescotrombetta98.github.io](https://francescotrombetta98.github.io)
