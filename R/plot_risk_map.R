#' Cartographier le risque d'incendie
#'
#' Trace une carte du risque d'incendie (FWI spatialise, probabilite ou indice
#' composite) avec une legende automatique et un export optionnel en PNG ou
#' PDF.
#'
#' @param x `SpatRaster` a cartographier (couche unique). Si plusieurs couches
#'   sont fournies, la premiere est utilisee, sauf indication de `layer`.
#' @param layer Nom ou indice de la couche a tracer.
#' @param title Titre de la carte.
#' @param type `"continuous"` ou `"classified"` (pour un raster categoriel).
#' @param palette Palette de couleurs ([grDevices::hcl.colors()] par defaut,
#'   du vert au rouge).
#' @param fire_points Objet `sf` optionnel a superposer (par ex. historiques
#'   d'incendies).
#' @param export Chemin de sortie `.png` ou `.pdf`. `NULL` pour afficher
#'   seulement.
#' @param width,height,res Dimensions (pixels) et resolution du fichier
#'   exporte.
#'
#' @return De maniere invisible, le chemin du fichier exporte (ou `NULL`).
#'   Trace la carte comme effet de bord.
#'
#' @examples
#' \donttest{
#' ext <- c(-5, -4.5, 35, 35.5)
#' ndvi <- download_ndvi(ext, source = "simulate", n = 40)
#' plot_risk_map(ndvi, title = "NDVI simule")
#' }
#'
#' @importFrom grDevices hcl.colors png pdf dev.off
#' @export
plot_risk_map <- function(x, layer = 1, title = "Risque d'incendie",
                          type = c("continuous", "classified"),
                          palette = NULL, fire_points = NULL,
                          export = NULL,
                          width = 1000, height = 900, res = 120) {
  .require_pkg("terra", "la cartographie raster")
  type <- match.arg(type)
  if (terra::nlyr(x) > 1) x <- x[[layer]]
  if (is.null(palette)) {
    palette <- grDevices::hcl.colors(20, palette = "RdYlGn", rev = TRUE)
  }

  draw <- function() {
    terra::plot(x, main = title, col = palette,
                plg = list(title = names(x)))
    if (!is.null(fire_points)) {
      .require_pkg("sf", "la superposition de points")
      terra::points(terra::vect(fire_points), col = "black", pch = 3, cex = 0.7)
    }
  }

  if (!is.null(export)) {
    if (grepl("\\.pdf$", export, ignore.case = TRUE)) {
      grDevices::pdf(export, width = width / res, height = height / res)
    } else {
      grDevices::png(export, width = width, height = height, res = res)
    }
    draw(); grDevices::dev.off()
    return(invisible(export))
  }
  draw()
  invisible(NULL)
}
