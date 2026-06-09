# Fonctions utilitaires internes (non exportees)

#' Normalisation min-max d'un vecteur numerique
#'
#' Ramene les valeurs sur l'intervalle `[0, 1]`. Les valeurs manquantes sont
#' ignorees pour le calcul des bornes puis conservees dans la sortie.
#'
#' @param x Vecteur numerique.
#' @param lo,hi Bornes optionnelles. Si `NULL`, le minimum et le maximum
#'   observes sont utilises.
#' @return Vecteur numerique normalise sur `[0, 1]`.
#' @keywords internal
#' @noRd
.normalize01 <- function(x, lo = NULL, hi = NULL) {
  if (is.null(lo)) lo <- min(x, na.rm = TRUE)
  if (is.null(hi)) hi <- max(x, na.rm = TRUE)
  if (!is.finite(lo) || !is.finite(hi) || hi <= lo) {
    return(rep(0, length(x)))
  }
  out <- (x - lo) / (hi - lo)
  pmin(pmax(out, 0), 1)
}

#' Classification d'un vecteur numerique en classes de risque
#'
#' @param x Vecteur numerique (typiquement un indice normalise).
#' @param breaks Bornes des classes (longueur = nombre de classes + 1).
#' @param labels Etiquettes des classes.
#' @return Facteur ordonne des classes de risque.
#' @keywords internal
#' @noRd
.classify_risk <- function(x, breaks, labels) {
  cut(x, breaks = breaks, labels = labels, include.lowest = TRUE,
      right = TRUE, ordered_result = TRUE)
}

#' Verifie qu'un package suggere est disponible
#'
#' @param pkg Nom du package.
#' @param what Description de la fonctionnalite (pour le message).
#' @keywords internal
#' @noRd
.require_pkg <- function(pkg, what = NULL) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    msg <- sprintf("Le package '%s' est requis", pkg)
    if (!is.null(what)) msg <- sprintf("%s pour %s", msg, what)
    stop(msg, ". Installez-le avec install.packages('", pkg, "').",
         call. = FALSE)
  }
  invisible(TRUE)
}

#' Construit une grille raster vide a partir d'une emprise
#'
#' @param ext Objet `terra::SpatExtent` ou vecteur `c(xmin, xmax, ymin, ymax)`.
#' @param n Nombre de cellules par cote.
#' @param crs Systeme de coordonnees (chaine WKT ou EPSG).
#' @return Objet `SpatRaster` vide.
#' @keywords internal
#' @noRd
.empty_raster <- function(ext, n = 60, crs = "EPSG:4326") {
  if (!inherits(ext, "SpatExtent")) ext <- terra::ext(ext)
  terra::rast(ext, nrows = n, ncols = n, crs = crs)
}

#' Lisse un champ aleatoire pour simuler une autocorrelation spatiale
#'
#' @param r Objet `SpatRaster`.
#' @param w Taille de la fenetre de lissage (impair).
#' @return `SpatRaster` lisse.
#' @keywords internal
#' @noRd
.smooth_field <- function(r, w = 5) {
  terra::focal(r, w = w, fun = mean, na.rm = TRUE, expand = TRUE)
}
