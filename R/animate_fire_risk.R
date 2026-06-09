#' Animer l'evolution temporelle du risque d'incendie
#'
#' Genere une animation GIF a partir d'une serie de couches raster de risque
#' (par exemple une carte par jour ou par mois).
#'
#' @param risk_stack `SpatRaster` multi-couches : chaque couche represente un
#'   pas de temps.
#' @param output_gif Chemin du fichier GIF de sortie.
#' @param labels Etiquettes des pas de temps (par defaut, noms des couches).
#' @param fps Images par seconde.
#' @param palette Palette de couleurs.
#' @param width,height,res Dimensions et resolution des images.
#'
#' @return De maniere invisible, le chemin du GIF cree.
#'
#' @details
#' Chaque couche est rendue en PNG temporaire, puis les images sont assemblees
#' avec le package `gifski` (ou `magick` en repli). L'un des deux doit etre
#' installe.
#'
#' @examples
#' \donttest{
#' ext <- c(-5, -4.5, 35, 35.5)
#' base <- download_ndvi(ext, source = "simulate", n = 30)
#' series <- c(base, base * 1.1, base * 0.8)
#' names(series) <- c("jour1", "jour2", "jour3")
#' gif <- animate_fire_risk(series, tempfile(fileext = ".gif"))
#' }
#'
#' @importFrom grDevices png dev.off hcl.colors
#' @export
animate_fire_risk <- function(risk_stack,
                              output_gif = "fire_risk.gif",
                              labels = NULL, fps = 2, palette = NULL,
                              width = 800, height = 720, res = 110) {
  .require_pkg("terra", "le rendu raster")
  has_gifski <- requireNamespace("gifski", quietly = TRUE)
  has_magick <- requireNamespace("magick", quietly = TRUE)
  if (!has_gifski && !has_magick) {
    stop("L'animation requiert 'gifski' ou 'magick'. ",
         "Installez l'un des deux.", call. = FALSE)
  }
  n <- terra::nlyr(risk_stack)
  if (n < 2) stop("'risk_stack' doit contenir au moins 2 couches.",
                  call. = FALSE)
  if (is.null(labels)) labels <- names(risk_stack)
  if (is.null(palette)) {
    palette <- grDevices::hcl.colors(20, palette = "RdYlGn", rev = TRUE)
  }
  # Echelle commune pour toutes les images
  mm <- terra::minmax(risk_stack)
  zlim <- c(min(mm["min", ], na.rm = TRUE), max(mm["max", ], na.rm = TRUE))

  tmpdir <- tempfile("ffr_frames_"); dir.create(tmpdir)
  on.exit(unlink(tmpdir, recursive = TRUE), add = TRUE)
  png_files <- character(n)
  for (i in seq_len(n)) {
    png_files[i] <- file.path(tmpdir, sprintf("frame_%03d.png", i))
    grDevices::png(png_files[i], width = width, height = height, res = res)
    terra::plot(risk_stack[[i]], main = labels[i], col = palette, range = zlim)
    grDevices::dev.off()
  }

  if (has_gifski) {
    gifski::gifski(png_files, gif_file = output_gif, delay = 1 / fps,
                   width = width, height = height, progress = FALSE)
  } else {
    imgs <- magick::image_read(png_files)
    anim <- magick::image_animate(imgs, fps = fps)
    magick::image_write(anim, output_gif)
  }
  invisible(output_gif)
}
