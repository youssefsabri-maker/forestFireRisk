#' Entrainer un modele Random Forest presence / pseudo-absence
#'
#' Construit un jeu d'apprentissage a partir des points d'incendie (presences)
#' et de pseudo-absences generees aleatoirement, extrait les variables
#' explicatives depuis des couches raster, puis entraine un classifieur
#' Random Forest avec separation apprentissage / test.
#'
#' @param fire_points Objet `sf` de points d'incendie (presences).
#' @param predictors `SpatRaster` multi-couches des variables explicatives
#'   (par ex. NDVI, pente, occupation du sol, FWI).
#' @param study_area Zone d'etude (`sf`, `SpatExtent` ou emprise) ou les
#'   pseudo-absences sont echantillonnees. Si `NULL`, l'emprise des
#'   `predictors` est utilisee.
#' @param ratio Rapport pseudo-absences : presences (par ex. 1 pour 1:1,
#'   10 pour 1:10).
#' @param buffer Distance minimale (dans l'unite du CRS) entre une
#'   pseudo-absence et une presence. `NULL` desactive le filtre.
#' @param split Proportion de donnees affectees a l'apprentissage.
#' @param ntree Nombre d'arbres.
#' @param seed Graine aleatoire.
#'
#' @return Une liste de classe `"ffr_rf"` contenant : `model` (objet
#'   `randomForest`), `importance` (`data.frame`), `train`, `test`,
#'   `predictors` (noms), et `test_prob` (probabilites predites sur le test).
#'
#' @details
#' Les pseudo-absences representent des absences supposees d'incendie ; elles
#' sont tirees aleatoirement dans la zone d'etude en evitant le voisinage
#' immediat des presences (autocorrelation spatiale). Cette approche
#' presence / pseudo-absence est standard pour les modeles Random Forest.
#'
#' @references
#' Barbet-Massin, M. et al. (2012). Selecting pseudo-absences for species
#' distribution models. Methods in Ecology and Evolution, 3(2), 327-338.
#'
#' @examples
#' \donttest{
#' ext <- c(-5, -4.5, 35, 35.5)
#' ndvi  <- download_ndvi(ext, source = "simulate", n = 40)
#' dem   <- load_dem(ext, source = "simulate", n = 40)
#' preds <- c(ndvi, dem[["slope"]])
#' set.seed(1)
#' pts <- sf::st_as_sf(data.frame(
#'   lon = runif(30, -5, -4.5), lat = runif(30, 35, 35.5)),
#'   coords = c("lon", "lat"), crs = 4326)
#' rf <- train_rf_model(pts, preds, study_area = ext, ntree = 100)
#' rf$importance
#' }
#'
#' @export
train_rf_model <- function(fire_points, predictors, study_area = NULL,
                           ratio = 1, buffer = NULL, split = 0.7,
                           ntree = 500, seed = 123) {
  .require_pkg("terra", "l'extraction raster")
  .require_pkg("sf", "la manipulation spatiale")
  .require_pkg("randomForest", "l'apprentissage Random Forest")

  if (is.null(study_area)) study_area <- terra::ext(predictors)
  ext <- .study_extent(study_area)

  set.seed(seed)
  n_pres <- nrow(fire_points)
  n_abs  <- max(1, round(ratio * n_pres))

  # Generation des pseudo-absences dans l'emprise
  xr <- as.vector(ext)[1:2]; yr <- as.vector(ext)[3:4]
  cand <- data.frame(
    x = stats::runif(n_abs * 5, xr[1], xr[2]),
    y = stats::runif(n_abs * 5, yr[1], yr[2])
  )
  pres_xy <- sf::st_coordinates(fire_points)
  if (!is.null(buffer)) {
    keep <- vapply(seq_len(nrow(cand)), function(i) {
      d <- sqrt((pres_xy[, 1] - cand$x[i])^2 + (pres_xy[, 2] - cand$y[i])^2)
      all(d > buffer)
    }, logical(1))
    cand <- cand[keep, , drop = FALSE]
  }
  cand <- cand[seq_len(min(n_abs, nrow(cand))), , drop = FALSE]

  # Extraction des variables explicatives
  ex_pres <- terra::extract(predictors, pres_xy)
  ex_abs  <- terra::extract(predictors, as.matrix(cand))
  # terra >= 1.7 inclut une colonne ID en premiere position — on la retire
  if ("ID" %in% names(ex_pres)) ex_pres <- ex_pres[, -1, drop = FALSE]
  if ("ID" %in% names(ex_abs))  ex_abs  <- ex_abs[,  -1, drop = FALSE]

  df_pres <- data.frame(fire = 1L, ex_pres)
  df_abs  <- data.frame(fire = 0L, ex_abs)
  dat <- rbind(df_pres, df_abs)
  dat <- dat[stats::complete.cases(dat), , drop = FALSE]
  dat$fire <- factor(dat$fire, levels = c(0, 1))
  if (nrow(dat) < 10) {
    stop("Trop peu de points valides apres extraction (", nrow(dat), ").",
         call. = FALSE)
  }

  # Separation apprentissage / test
  idx <- sample(seq_len(nrow(dat)), size = floor(split * nrow(dat)))
  train <- dat[idx, , drop = FALSE]
  test  <- dat[-idx, , drop = FALSE]

  model <- randomForest::randomForest(
    fire ~ ., data = train, ntree = ntree, importance = TRUE
  )
  imp <- as.data.frame(randomForest::importance(model))
  imp$variable <- rownames(imp)
  rownames(imp) <- NULL

  test_prob <- stats::predict(model, test, type = "prob")[, "1"]

  structure(
    list(model = model, importance = imp, train = train, test = test,
         predictors = names(predictors), test_prob = test_prob),
    class = "ffr_rf"
  )
}
