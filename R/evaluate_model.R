#' Evaluer les performances d'un modele Random Forest
#'
#' Calcule les principales metriques de classification (accuracy, precision,
#' rappel, F1, specificite, AUC) et produit une matrice de confusion ainsi
#' qu'une courbe ROC.
#'
#' @param rf_result Objet `"ffr_rf"` renvoye par `train_rf_model()`.
#' @param threshold Seuil de probabilite pour la classe positive (incendie).
#' @param plot_roc Si `TRUE`, trace la courbe ROC.
#' @param roc_export Chemin de fichier (`.png` ou `.pdf`) pour exporter la
#'   courbe ROC. `NULL` pour ne pas exporter.
#'
#' @return Une liste contenant : `metrics` (`data.frame` des metriques),
#'   `confusion` (matrice de confusion) et `auc` (valeur numerique).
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
#' ev <- evaluate_model(rf, plot_roc = FALSE)
#' ev$metrics
#' }
#'
#' @importFrom grDevices png pdf dev.off
#' @export
evaluate_model <- function(rf_result, threshold = 0.5,
                           plot_roc = TRUE, roc_export = NULL) {
  if (!inherits(rf_result, "ffr_rf")) {
    stop("'rf_result' doit etre un objet renvoye par train_rf_model().",
         call. = FALSE)
  }
  .require_pkg("pROC", "le calcul de l'AUC et de la courbe ROC")

  obs  <- rf_result$test$fire
  prob <- rf_result$test_prob
  pred <- factor(ifelse(prob >= threshold, "1", "0"), levels = c("0", "1"))

  cm <- table(Observe = obs, Predit = pred)
  tn <- if ("0" %in% rownames(cm) && "0" %in% colnames(cm)) cm["0", "0"] else 0
  fp <- if ("0" %in% rownames(cm) && "1" %in% colnames(cm)) cm["0", "1"] else 0
  fn <- if ("1" %in% rownames(cm) && "0" %in% colnames(cm)) cm["1", "0"] else 0
  tp <- if ("1" %in% rownames(cm) && "1" %in% colnames(cm)) cm["1", "1"] else 0

  accuracy    <- (tp + tn) / max(1, (tp + tn + fp + fn))
  precision   <- if ((tp + fp) > 0) tp / (tp + fp) else NA_real_
  recall      <- if ((tp + fn) > 0) tp / (tp + fn) else NA_real_
  specificity <- if ((tn + fp) > 0) tn / (tn + fp) else NA_real_
  f1 <- if (!is.na(precision) && !is.na(recall) && (precision + recall) > 0) {
    2 * precision * recall / (precision + recall)
  } else NA_real_

  roc_obj <- pROC::roc(response = obs, predictor = prob,
                       levels = c("0", "1"), direction = "<", quiet = TRUE)
  auc_val <- as.numeric(pROC::auc(roc_obj))

  if (plot_roc || !is.null(roc_export)) {
    draw <- function() {
      plot(roc_obj, col = "#B22222", lwd = 2,
           main = sprintf("Courbe ROC (AUC = %.3f)", auc_val))
    }
    if (!is.null(roc_export)) {
      if (grepl("\\.pdf$", roc_export, ignore.case = TRUE)) {
        grDevices::pdf(roc_export); draw(); grDevices::dev.off()
      } else {
        grDevices::png(roc_export, width = 800, height = 800, res = 120)
        draw(); grDevices::dev.off()
      }
    }
    if (plot_roc) draw()
  }

  metrics <- data.frame(
    metric = c("accuracy", "precision", "recall", "specificity", "f1", "auc"),
    value  = round(c(accuracy, precision, recall, specificity, f1, auc_val), 3)
  )
  list(metrics = metrics, confusion = cm, auc = auc_val, roc = roc_obj)
}
