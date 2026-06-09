#' Calculer le VIF et eliminer la multicolinearite
#'
#' Calcule le Variance Inflation Factor (VIF) pour un ensemble de variables
#' explicatives et, optionnellement, elimine les variables dont le VIF depasse
#' un seuil selon la methode pas-a-pas (*stepwise*) vue en cours.
#'
#' @param x `data.frame` numerique des variables explicatives, ou `SpatRaster`
#'   multi-couches (les valeurs sont alors extraites pour un echantillon de
#'   cellules).
#' @param threshold Seuil de VIF au-dessus duquel une variable est eliminee.
#'   La convention usuelle est 5 ou 10. `NULL` pour calculer sans eliminer.
#' @param n_sample Nombre de cellules echantillonnees si `x` est un
#'   `SpatRaster` (pour limiter le temps de calcul).
#' @param verbose Si `TRUE`, affiche les etapes d'elimination.
#'
#' @return Une liste contenant :
#' \describe{
#'   \item{vif}{`data.frame` des VIF finaux (apres elimination eventuelle).}
#'   \item{excluded}{Vecteur des variables eliminees.}
#'   \item{retained}{Vecteur des variables retenues.}
#' }
#'
#' @details
#' Le VIF mesure a quel point la variance d'un coefficient de regression est
#' « gonflee » par la colinearite entre predicteurs. Pour chaque variable
#' \eqn{X_j}, on realise une regression lineaire \eqn{X_j \sim} les autres
#' variables et le VIF vaut \eqn{1 / (1 - R^2_j)}. Un VIF de 10 signifie que
#' 90 \% de l'information de la variable est deja expliquee par les autres.
#'
#' L'elimination pas-a-pas retire la variable au VIF le plus eleve, recalcule
#' les VIF, et repete jusqu'a ce que toutes soient sous le seuil.
#'
#' @references
#' Seance 4, Mme Zineb Elgorai — Multicolinearite et VIF.
#'
#' Dormann, C. F. et al. (2013). Collinearity: a review of methods to deal
#' with it and a simulation study evaluating their performance. Ecography,
#' 36(1), 27-46.
#'
#' @examples
#' set.seed(1)
#' d <- data.frame(bio1 = rnorm(200), bio2 = rnorm(200), bio3 = rnorm(200))
#' d$bio4 <- d$bio1 * 0.95 + rnorm(200, 0, 0.3)   # colineaire avec bio1
#' calc_vif(d, threshold = 5)
#'
#' @export
calc_vif <- function(x, threshold = 10, n_sample = 5000, verbose = TRUE) {

  # Si SpatRaster, echantillonner en data.frame

  if (inherits(x, "SpatRaster")) {
    .require_pkg("terra", "l'extraction raster")
    n <- min(n_sample, terra::ncell(x))
    x <- as.data.frame(terra::spatSample(x, size = n, method = "random",
                                         na.rm = TRUE))
  }
  stopifnot(is.data.frame(x))
  x <- x[, vapply(x, is.numeric, logical(1)), drop = FALSE]
  x <- x[stats::complete.cases(x), , drop = FALSE]
  if (ncol(x) < 2) stop("Au moins 2 variables numeriques sont requises.",
                         call. = FALSE)

  compute_vif <- function(df) {
    vifs <- vapply(names(df), function(var) {
      y <- df[[var]]
      others <- df[, setdiff(names(df), var), drop = FALSE]
      fit <- stats::lm(y ~ ., data = others)
      r2 <- summary(fit)$r.squared
      1 / (1 - r2)
    }, numeric(1))
    data.frame(variable = names(vifs), vif = round(as.numeric(vifs), 2),
               stringsAsFactors = FALSE, row.names = NULL)
  }

  excluded <- character(0)
  current <- x

  if (!is.null(threshold)) {
    repeat {
      vdf <- compute_vif(current)
      worst <- which.max(vdf$vif)
      if (vdf$vif[worst] <= threshold) break
      dropped <- vdf$variable[worst]
      if (verbose) {
        message("VIF ", dropped, " = ", vdf$vif[worst],
                " > ", threshold, " -> elimination")
      }
      excluded <- c(excluded, dropped)
      current <- current[, setdiff(names(current), dropped), drop = FALSE]
      if (ncol(current) < 2) break
    }
  }

  list(
    vif = compute_vif(current),
    excluded = excluded,
    retained = names(current)
  )
}
