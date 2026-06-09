#' Obtenir une couche NDVI
#'
#' Charge une image NDVI depuis un fichier raster local, ou genere une couche
#' NDVI simulee et spatialement coherente sur la zone d'etude.
#'
#' @param study_area Objet `sf` ou `SpatExtent`, ou vecteur
#'   `c(xmin, xmax, ymin, ymax)` definissant la zone d'etude.
#' @param source `"local"` pour lire `local_path`, `"simulate"` pour generer
#'   une couche d'exemple.
#' @param local_path Chemin d'un fichier raster NDVI (utilise si
#'   `source = "local"`).
#' @param n Resolution de la grille simulee (cellules par cote).
#' @param crs Systeme de coordonnees.
#' @param seed Graine aleatoire pour la reproductibilite de la simulation.
#'
#' @return Un `SpatRaster` NDVI (valeurs typiquement entre -0.1 et 0.9),
#'   nomme `"ndvi"`.
#'
#' @details
#' La simulation produit un champ aleatoire lisse pour imiter
#' l'autocorrelation spatiale de la vegetation. Pour des donnees reelles,
#' les sources recommandees sont :
#'
#' - **MODIS** (produit MOD13Q1, resolution 250 m, 16 jours) via NASA
#'   Earthdata : <https://lpdaac.usgs.gov/products/mod13q1v061/>
#' - **Sentinel-2** (bandes B4/B8, resolution 10 m) via Copernicus Data
#'   Space : <https://dataspace.copernicus.eu>
#'
#' Telechargez l'image GeoTIFF puis passez son chemin a `local_path` avec
#' `source = "local"`.
#'
#' @references
#' Didan, K. (2021). MODIS/Terra Vegetation Indices 16-Day L3 Global 250m
#' SIN Grid V061. NASA EOSDIS LP DAAC.
#' doi: 10.5067/MODIS/MOD13Q1.061
#'
#' @examples
#' ndvi <- download_ndvi(c(-5, -4.5, 35, 35.5), source = "simulate", n = 40)
#' terra::global(ndvi, "mean", na.rm = TRUE)
#'
#' @importFrom stats rnorm
#' @export
download_ndvi <- function(study_area,
                          source = c("simulate", "local"),
                          local_path = NULL,
                          n = 60,
                          crs = "EPSG:4326",
                          seed = 42) {
  source <- match.arg(source)
  .require_pkg("terra", "la manipulation raster")

  if (source == "local") {
    if (is.null(local_path) || !file.exists(local_path)) {
      stop("source = 'local' requiert un 'local_path' valide.", call. = FALSE)
    }
    r <- terra::rast(local_path)
    names(r) <- "ndvi"
    return(r)
  }

  ext <- .study_extent(study_area)
  set.seed(seed)
  r <- .empty_raster(ext, n = n, crs = crs)
  terra::values(r) <- stats::rnorm(terra::ncell(r))
  r <- .smooth_field(r, w = 7)
  # Mise a l'echelle vers une plage NDVI plausible
  r <- .normalize_rast(r) * 0.8 + 0.05
  names(r) <- "ndvi"
  r
}

# Convertit study_area en SpatExtent
.study_extent <- function(study_area) {
  if (inherits(study_area, "SpatExtent")) return(study_area)
  if (inherits(study_area, "sf")) {
    bb <- sf::st_bbox(study_area)
    return(terra::ext(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]]))
  }
  terra::ext(study_area)
}

# Normalise les valeurs d'un SpatRaster sur [0, 1]
.normalize_rast <- function(r) {
  mm <- terra::minmax(r)
  lo <- as.numeric(mm[1, 1]); hi <- as.numeric(mm[2, 1])
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) return(r * 0)
  (r - lo) / (hi - lo)
}
