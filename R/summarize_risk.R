#' Resumer spatialement le niveau de risque d'incendie
#'
#' Calcule des statistiques descriptives et la repartition par classe sur un
#' raster de risque. Utile pour le bulletin ou pour comparer des scenarios.
#'
#' @param risk `SpatRaster` de risque (score continu ou probabilite).
#' @param breaks Bornes des classes de risque (longueur = nombre de classes + 1).
#' @param labels Etiquettes des classes.
#' @param study_area Objet `sf` optionnel pour restreindre le calcul a une
#'   sous-zone (decoupage).
#'
#' @return Une liste contenant :
#' \describe{
#'   \item{stats}{`data.frame` de statistiques (min, max, moyenne, ecart-type,
#'     mediane).}
#'   \item{classes}{`data.frame` du nombre de cellules, de la proportion et de
#'     la superficie estimee par classe de risque.}
#' }
#'
#' @examples
#' ext <- c(-5, -4.5, 35, 35.5)
#' ndvi <- download_ndvi(ext, source = "simulate", n = 40)
#' dem  <- load_dem(ext, source = "simulate", n = 40)
#' lc   <- load_landcover(ext, source = "simulate", n = 40)
#' risk <- calculate_risk_index(fwi = 60, ndvi = ndvi,
#'                              slope = dem[["slope"]], landcover = lc)
#' summarize_risk(risk[["risk_score"]])
#'
#' @export
summarize_risk <- function(risk,
                           breaks = c(0, 1 / 3, 2 / 3, 1),
                           labels = c("faible", "moyen", "eleve"),
                           study_area = NULL) {
  .require_pkg("terra", "le resume spatial")
  if (terra::nlyr(risk) > 1) risk <- risk[[1]]
  if (!is.null(study_area)) {
    .require_pkg("sf", "le decoupage spatial")
    risk <- terra::mask(terra::crop(risk, terra::vect(study_area)),
                        terra::vect(study_area))
  }

  vals <- terra::values(risk)[, 1]
  vals <- vals[!is.na(vals)]

  stats_df <- data.frame(
    statistique = c("min", "max", "moyenne", "ecart_type", "mediane"),
    valeur = round(c(min(vals), max(vals), mean(vals), stats::sd(vals),
                     stats::median(vals)), 4)
  )

  cls <- .classify_risk(vals, breaks = breaks, labels = labels)
  tbl <- table(cls)
  cell_area <- prod(terra::res(risk))  # approx. en degres carres ou m2
  classes_df <- data.frame(
    classe = names(tbl),
    n_cellules = as.integer(tbl),
    proportion = round(as.numeric(tbl) / sum(tbl), 3),
    superficie_approx = round(as.numeric(tbl) * cell_area, 4),
    stringsAsFactors = FALSE
  )

  list(stats = stats_df, classes = classes_df)
}
