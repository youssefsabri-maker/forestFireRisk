#' Charger un modele numerique de terrain et deriver la pente
#'
#' Charge un MNT (altitude) depuis un fichier raster local, le telecharge
#' depuis la base SRTM, ou genere un relief simule, puis calcule la pente.
#' Permet le decoupage et la reprojection sur la zone d'etude.
#'
#' @param study_area Zone d'etude (`sf`, `SpatExtent` ou vecteur d'emprise).
#'   Requis pour `source = "simulate"` ou `"download"`, et pour le decoupage.
#' @param source `"local"`, `"simulate"` ou `"download"` (SRTM via le package
#'   `geodata`, sans identifiants).
#' @param local_path Chemin d'un raster d'altitude (utilise si
#'   `source = "local"`).
#' @param compute_slope Si `TRUE`, calcule la pente (en degres) via
#'   [terra::terrain()].
#' @param n Resolution de la grille simulee.
#' @param crs Systeme de coordonnees.
#' @param seed Graine aleatoire.
#'
#' @return Un `SpatRaster` a une couche (`"elevation"`) ou deux couches
#'   (`"elevation"`, `"slope"`) si `compute_slope = TRUE`.
#'
#' @details
#' La source **SRTM** (Shuttle Radar Topography Mission, ~90 m) est
#' telechargee via le package `geodata` (`geodata::elevation_30s()`). Ce
#' package n'est pas requis pour les sources `"local"` et `"simulate"`.
#' Une alternative est de telecharger manuellement le MNT depuis
#' <https://srtm.csi.cgiar.org> puis d'utiliser `source = "local"`.
#'
#' @references
#' Farr, T. G. et al. (2007). The Shuttle Radar Topography Mission. Reviews
#' of Geophysics, 45(2). doi: 10.1029/2005RG000183
#'
#' @examples
#' dem <- load_dem(c(-5, -4.5, 35, 35.5), source = "simulate", n = 40)
#' names(dem)
#'
#' @export
load_dem <- function(study_area = NULL,
                     source = c("simulate", "local", "download"),
                     local_path = NULL,
                     compute_slope = TRUE,
                     n = 60,
                     crs = "EPSG:4326",
                     seed = 11) {
  source <- match.arg(source)
  .require_pkg("terra", "la manipulation raster")

  if (source == "local") {
    if (is.null(local_path) || !file.exists(local_path)) {
      stop("source = 'local' requiert un 'local_path' valide.", call. = FALSE)
    }
    dem <- terra::rast(local_path)
    if (!is.null(study_area)) {
      dem <- terra::crop(dem, .study_extent(study_area))
    }
  } else if (source == "download") {
    .require_pkg("geodata", "le telechargement SRTM")
    if (is.null(study_area)) {
      stop("source = 'download' requiert 'study_area'.", call. = FALSE)
    }
    ext <- .study_extent(study_area)
    # SRTM ~1 km via geodata (sans identifiants).
    # local_path sert ici de code pays ISO 3 lettres (ex. "MAR").
    country <- if (!is.null(local_path)) local_path else "MAR"
    dem_dl <- geodata::elevation_30s(country = country, path = tempdir())
    dem <- terra::crop(dem_dl, ext)
  } else {
    if (is.null(study_area)) {
      stop("source = 'simulate' requiert 'study_area'.", call. = FALSE)
    }
    ext <- .study_extent(study_area)
    set.seed(seed)
    dem <- .empty_raster(ext, n = n, crs = crs)
    terra::values(dem) <- stats::rnorm(terra::ncell(dem))
    dem <- .smooth_field(dem, w = 9)
    dem <- .normalize_rast(dem) * 1800 + 100  # altitudes 100-1900 m
  }
  names(dem) <- "elevation"

  if (compute_slope) {
    slope <- terra::terrain(dem, v = "slope", unit = "degrees")
    names(slope) <- "slope"
    return(c(dem, slope))
  }
  dem
}
