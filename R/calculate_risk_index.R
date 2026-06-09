#' Calculer un indice de risque d'incendie composite
#'
#' Combine plusieurs facteurs environnementaux (indice meteo FWI, NDVI, pente,
#' occupation du sol) en un score de risque normalise, puis le classe en trois
#' niveaux.
#'
#' @param fwi Indice FWI : soit un `SpatRaster`, soit une valeur numerique
#'   unique (appliquee uniformement a toute la zone).
#' @param ndvi `SpatRaster` NDVI. Une vegetation dense (NDVI eleve) **diminue**
#'   le risque ; la fonction utilise donc le complement.
#' @param slope `SpatRaster` de pente (degres). Une pente forte **augmente** le
#'   risque.
#' @param landcover `SpatRaster` categoriel d'occupation du sol.
#' @param lc_weights Vecteur nomme de poids de risque par classe d'occupation
#'   du sol (entre 0 et 1). Par defaut : foret/broussailles eleves, urbain/eau
#'   faibles.
#' @param weights Vecteur nomme de ponderation des quatre facteurs
#'   (`fwi`, `ndvi`, `slope`, `landcover`). Renormalise automatiquement.
#' @param breaks,labels Bornes et etiquettes des trois classes de risque.
#'
#' @return Un `SpatRaster` a deux couches : `"risk_score"` (continu, 0 a 1) et
#'   `"risk_class"` (categoriel, 3 niveaux).
#'
#' @details
#' Toutes les couches sont realignees sur la grille du NDVI par reechantillon-
#' nage. Chaque facteur est normalise sur `[0, 1]`, oriente dans le sens du
#' risque, puis combine par moyenne ponderee.
#'
#' @examples
#' ext <- c(-5, -4.5, 35, 35.5)
#' ndvi  <- download_ndvi(ext, source = "simulate", n = 40)
#' dem   <- load_dem(ext, source = "simulate", n = 40)
#' lc    <- load_landcover(ext, source = "simulate", n = 40)
#' risk  <- calculate_risk_index(fwi = 70, ndvi = ndvi,
#'                               slope = dem[["slope"]], landcover = lc)
#' names(risk)
#'
#' @export
calculate_risk_index <- function(fwi, ndvi, slope, landcover,
                                 lc_weights = c("1" = 0.9, "2" = 1.0,
                                                "3" = 0.4, "4" = 0.2,
                                                "5" = 0.0),
                                 weights = c(fwi = 0.40, ndvi = 0.25,
                                             slope = 0.20, landcover = 0.15),
                                 breaks = c(0, 1 / 3, 2 / 3, 1),
                                 labels = c("faible", "moyen", "eleve")) {
  .require_pkg("terra", "le calcul de l'indice de risque")

  template <- ndvi
  # FWI : raster ou scalaire
  if (inherits(fwi, "SpatRaster")) {
    fwi_r <- terra::resample(fwi, template)
  } else {
    fwi_r <- template
    terra::values(fwi_r) <- as.numeric(fwi)[1]
  }
  slope_r <- terra::resample(slope, template)
  lc_r    <- terra::resample(landcover, template, method = "near")

  # Normalisation et orientation dans le sens du risque
  fwi_n   <- .normalize_rast(fwi_r)
  veg_dry <- 1 - .normalize_rast(ndvi)        # NDVI faible => risque eleve
  slope_n <- .normalize_rast(slope_r)
  lc_risk <- terra::classify(
    lc_r,
    cbind(as.numeric(names(lc_weights)), as.numeric(lc_weights))
  )

  w <- weights / sum(weights)
  score <- w[["fwi"]] * fwi_n + w[["ndvi"]] * veg_dry +
    w[["slope"]] * slope_n + w[["landcover"]] * lc_risk
  score <- .normalize_rast(score)
  names(score) <- "risk_score"

  risk_class <- terra::classify(
    score,
    cbind(breaks[-length(breaks)], breaks[-1], seq_along(labels))
  )
  levels(risk_class) <- data.frame(id = seq_along(labels), risk = labels)
  names(risk_class) <- "risk_class"

  c(score, risk_class)
}
