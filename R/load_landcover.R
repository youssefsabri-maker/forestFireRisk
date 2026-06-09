#' Charger une couche d'occupation du sol
#'
#' Charge une carte d'occupation du sol depuis un fichier raster local (ESA
#' WorldCover, Corine Land Cover, etc.) ou genere une couche categorielle
#' simulee, puis applique une reclassification simple vers des classes
#' pertinentes pour le risque d'incendie.
#'
#' @param study_area Zone d'etude (`sf`, `SpatExtent` ou vecteur d'emprise).
#'   Requis pour `source = "simulate"`.
#' @param source `"local"` ou `"simulate"`.
#' @param local_path Chemin d'un raster d'occupation du sol.
#' @param reclass Matrice de reclassification a deux colonnes
#'   (`ancienne_valeur`, `nouvelle_valeur`) passee a [terra::classify()].
#'   Optionnel.
#' @param n Resolution de la grille simulee.
#' @param crs Systeme de coordonnees.
#' @param seed Graine aleatoire.
#'
#' @return Un `SpatRaster` categoriel `"landcover"`. Les classes simulees
#'   sont : 1 = foret, 2 = broussailles, 3 = agriculture, 4 = urbain,
#'   5 = eau.
#'
#' @details
#' Les sources recommandees pour des donnees reelles sont :
#'
#' - **ESA WorldCover** (10 m, global) :
#'   <https://esa-worldcover.org/en>
#' - **Corine Land Cover** (100 m, Europe) :
#'   <https://land.copernicus.eu/pan-european/corine-land-cover>
#'
#' @references
#' Zanaga, D. et al. (2022). ESA WorldCover 10 m 2021 v200. doi:
#' 10.5281/zenodo.7254221
#'
#' @examples
#' lc <- load_landcover(c(-5, -4.5, 35, 35.5), source = "simulate", n = 40)
#' terra::freq(lc)
#'
#' @export
load_landcover <- function(study_area = NULL,
                           source = c("simulate", "local"),
                           local_path = NULL,
                           reclass = NULL,
                           n = 60,
                           crs = "EPSG:4326",
                           seed = 7) {
  source <- match.arg(source)
  .require_pkg("terra", "la manipulation raster")

  if (source == "local") {
    if (is.null(local_path) || !file.exists(local_path)) {
      stop("source = 'local' requiert un 'local_path' valide.", call. = FALSE)
    }
    r <- terra::rast(local_path)
  } else {
    if (is.null(study_area)) {
      stop("source = 'simulate' requiert 'study_area'.", call. = FALSE)
    }
    ext <- .study_extent(study_area)
    set.seed(seed)
    base <- .empty_raster(ext, n = n, crs = crs)
    terra::values(base) <- stats::rnorm(terra::ncell(base))
    base <- .smooth_field(base, w = 9)
    # Discretisation en 5 classes via quantiles
    vals <- terra::values(base)[, 1]
    qs <- stats::quantile(vals, probs = c(.35, .6, .8, .92), na.rm = TRUE)
    br <- c(-Inf, as.numeric(qs), Inf)
    r <- terra::classify(base, cbind(br[-length(br)], br[-1], 1:5))
  }

  if (!is.null(reclass)) {
    r <- terra::classify(r, reclass)
  }
  names(r) <- "landcover"
  r
}
