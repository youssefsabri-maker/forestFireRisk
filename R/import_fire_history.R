#' Importer un historique d'incendies
#'
#' Lit un fichier d'historique d'incendies (export EFFIS ou CSV local),
#' nettoie les coordonnees, supprime les doublons et convertit le tout en
#' objet spatial `sf`.
#'
#' @param path Chemin du fichier CSV.
#' @param lon_col,lat_col Noms des colonnes de longitude et latitude.
#' @param date_col Nom de la colonne de date (optionnel).
#' @param area_col Nom de la colonne de surface brulee (optionnel).
#' @param crs Systeme de coordonnees d'entree (code EPSG ; defaut 4326).
#' @param date_format Format de date (voir [base::strptime()]). Si `NULL`,
#'   conversion automatique.
#' @param dedup Si `TRUE`, supprime les enregistrements de coordonnees
#'   identiques.
#' @param na_strings Chaines interpretees comme valeurs manquantes.
#'
#' @return Un objet `sf` de points (geometrie POINT) avec les attributs
#'   nettoyes.
#'
#' @details
#' La fonction attend un fichier tabulaire contenant au minimum des colonnes
#' de longitude et de latitude. Les lignes sans coordonnees valides sont
#' retirees. La source recommandee pour le bassin mediterraneen est le
#' **European Forest Fire Information System** (EFFIS) :
#' <https://effis.jrc.ec.europa.eu>. Les exports EFFIS fournissent des CSV
#' avec longitude, latitude, date et surface brulee.
#'
#' @references
#' San-Miguel-Ayanz, J. et al. (2012). Comprehensive Monitoring of
#' Wildfires in Europe. JRC Scientific and Policy Reports, EUR 26791 EN.
#'
#' @examples
#' tmp <- tempfile(fileext = ".csv")
#' utils::write.csv(
#'   data.frame(lon = c(-4.9, -4.7), lat = c(35.1, 35.2),
#'              date = c("2022-08-01", "2022-08-03"),
#'              area_ha = c(12, 4)),
#'   tmp, row.names = FALSE)
#' fires <- import_fire_history(tmp, lon_col = "lon", lat_col = "lat",
#'                              date_col = "date", area_col = "area_ha")
#' fires
#'
#' @export
import_fire_history <- function(path,
                                lon_col = "lon", lat_col = "lat",
                                date_col = NULL, area_col = NULL,
                                crs = 4326,
                                date_format = NULL,
                                dedup = TRUE,
                                na_strings = c("", "NA", "-999")) {
  .require_pkg("sf", "la conversion en objet spatial")
  df <- utils::read.csv(path, na.strings = na_strings,
                        stringsAsFactors = FALSE, check.names = TRUE)

  for (cc in c(lon_col, lat_col)) {
    if (!cc %in% names(df)) {
      stop("Colonne de coordonnees manquante : '", cc, "'.", call. = FALSE)
    }
  }
  df[[lon_col]] <- as.numeric(df[[lon_col]])
  df[[lat_col]] <- as.numeric(df[[lat_col]])

  # Nettoyage spatial : coordonnees valides uniquement
  valid <- is.finite(df[[lon_col]]) & is.finite(df[[lat_col]]) &
    abs(df[[lat_col]]) <= 90 & abs(df[[lon_col]]) <= 180
  df <- df[valid, , drop = FALSE]

  if (!is.null(date_col) && date_col %in% names(df)) {
    df[[date_col]] <- if (is.null(date_format)) {
      as.Date(as.character(df[[date_col]]))
    } else {
      as.Date(as.character(df[[date_col]]), format = date_format)
    }
  }
  if (!is.null(area_col) && area_col %in% names(df)) {
    df[[area_col]] <- as.numeric(df[[area_col]])
  }

  if (dedup) {
    df <- df[!duplicated(df[, c(lon_col, lat_col)]), , drop = FALSE]
  }
  if (nrow(df) == 0) {
    stop("Aucun enregistrement d'incendie valide apres nettoyage.",
         call. = FALSE)
  }

  sf::st_as_sf(df, coords = c(lon_col, lat_col), crs = crs, remove = FALSE)
}
