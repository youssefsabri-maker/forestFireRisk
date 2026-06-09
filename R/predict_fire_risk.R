#' Predire spatialement la probabilite d'incendie
#'
#' Applique un modele Random Forest entraine a une pile de couches raster pour
#' produire une carte continue de probabilite d'incendie, avec export GeoTIFF
#' optionnel.
#'
#' @param rf_result Objet `"ffr_rf"` renvoye par `train_rf_model()`.
#' @param predictors `SpatRaster` multi-couches contenant **les memes
#'   variables** que celles utilisees a l'apprentissage.
#' @param output_tif Chemin de sortie GeoTIFF. `NULL` pour ne rien ecrire.
#' @param classify Si `TRUE`, ajoute une couche de classes de risque.
#' @param breaks,labels Bornes et etiquettes des classes (si `classify`).
#'
#' @return Un `SpatRaster` de probabilite (`"fire_prob"`), eventuellement
#'   complete d'une couche `"fire_class"`.
#'
#' @examples
#' \donttest{
#' ext <- c(-5, -4.5, 35, 35.5)
#' preds <- c(download_ndvi(ext, source = "simulate", n = 40),
#'            load_dem(ext, source = "simulate", n = 40)[["slope"]])
#' set.seed(1)
#' pts <- sf::st_as_sf(data.frame(lon = runif(30, -5, -4.5),
#'                                lat = runif(30, 35, 35.5)),
#'                     coords = c("lon", "lat"), crs = 4326)
#' rf <- train_rf_model(pts, preds, study_area = ext, ntree = 100)
#' p  <- predict_fire_risk(rf, preds)
#' p
#' }
#'
#' @export
predict_fire_risk <- function(rf_result, predictors, output_tif = NULL,
                              classify = TRUE,
                              breaks = c(0, 1 / 3, 2 / 3, 1),
                              labels = c("faible", "moyen", "eleve")) {
  if (!inherits(rf_result, "ffr_rf")) {
    stop("'rf_result' doit etre un objet renvoye par train_rf_model().",
         call. = FALSE)
  }
  .require_pkg("terra", "la prediction spatiale")

  missing_v <- setdiff(rf_result$predictors, names(predictors))
  if (length(missing_v) > 0) {
    stop("Variables absentes des predictors : ",
         paste(missing_v, collapse = ", "), call. = FALSE)
  }
  predictors <- predictors[[rf_result$predictors]]

  prob_fun <- function(model, data, ...) {
    as.numeric(stats::predict(model, data, type = "prob")[, "1"])
  }
  prob <- terra::predict(predictors, rf_result$model, fun = prob_fun)
  names(prob) <- "fire_prob"

  out <- prob
  if (classify) {
    cls <- terra::classify(
      prob, cbind(breaks[-length(breaks)], breaks[-1], seq_along(labels))
    )
    levels(cls) <- data.frame(id = seq_along(labels), risk = labels)
    names(cls) <- "fire_class"
    out <- c(prob, cls)
  }

  if (!is.null(output_tif)) {
    terra::writeRaster(out[["fire_prob"]], output_tif, overwrite = TRUE)
  }
  out
}
