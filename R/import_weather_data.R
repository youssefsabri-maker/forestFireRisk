#' Importer des donnees meteorologiques journalieres
#'
#' Lit un ou plusieurs fichiers meteo (CSV ou Excel), fusionne les fichiers
#' multiples, convertit la colonne de dates et gere les valeurs manquantes.
#'
#' @param path Chemin d'un fichier, ou vecteur de chemins a fusionner.
#' @param format Format des fichiers : `"auto"` (deduit de l'extension),
#'   `"csv"` ou `"excel"`.
#' @param date_col Nom de la colonne de date.
#' @param date_format Format de date au sens de [base::strptime()]
#'   (ex. `"%Y-%m-%d"`). Si `NULL`, conversion automatique via
#'   [base::as.Date()].
#' @param na_strings Chaines a interpreter comme valeurs manquantes.
#' @param sep Separateur de champ pour les fichiers CSV.
#' @param na_action Traitement des `NA` numeriques : `"keep"` (defaut),
#'   `"drop"` (lignes incompletes supprimees) ou `"interpolate"`
#'   (interpolation lineaire colonne par colonne).
#'
#' @return Un `data.frame` meteo trie par date, avec la colonne de date au
#'   format `Date`.
#'
#' @details
#' Pour la lecture Excel, le package suggere `readxl` doit etre installe.
#' Lors d'une fusion multi-fichiers, seules les colonnes communes sont
#' conservees et les lignes dupliquees (meme date) sont retirees.
#'
#' @examples
#' tmp <- tempfile(fileext = ".csv")
#' utils::write.csv(
#'   data.frame(date = c("2023-07-01", "2023-07-02"),
#'              temp = c(31, 34), rh = c(40, 28),
#'              wind = c(3, 5), rain = c(0, 0)),
#'   tmp, row.names = FALSE)
#' meteo <- import_weather_data(tmp)
#' str(meteo)
#'
#' @importFrom utils read.csv
#' @export
import_weather_data <- function(path,
                                format = c("auto", "csv", "excel"),
                                date_col = "date",
                                date_format = NULL,
                                na_strings = c("", "NA", "-999", "9999"),
                                sep = ",",
                                na_action = c("keep", "drop", "interpolate")) {
  format <- match.arg(format)
  na_action <- match.arg(na_action)

  read_one <- function(p) {
    fmt <- format
    if (fmt == "auto") {
      fmt <- if (grepl("\\.xlsx?$", p, ignore.case = TRUE)) "excel" else "csv"
    }
    if (fmt == "excel") {
      .require_pkg("readxl", "la lecture de fichiers Excel")
      as.data.frame(readxl::read_excel(p, na = na_strings))
    } else {
      utils::read.csv(p, sep = sep, na.strings = na_strings,
                      stringsAsFactors = FALSE, check.names = TRUE)
    }
  }

  dfs <- lapply(path, read_one)

  # Fusion : intersection des colonnes communes
  if (length(dfs) > 1) {
    common <- Reduce(intersect, lapply(dfs, names))
    if (length(common) == 0) {
      stop("Les fichiers fournis n'ont aucune colonne en commun.",
           call. = FALSE)
    }
    dfs <- lapply(dfs, function(d) d[, common, drop = FALSE])
  }
  df <- do.call(rbind, dfs)
  rownames(df) <- NULL

  # Conversion de la date
  if (!date_col %in% names(df)) {
    stop("Colonne de date '", date_col, "' introuvable.", call. = FALSE)
  }
  df[[date_col]] <- if (is.null(date_format)) {
    as.Date(as.character(df[[date_col]]))
  } else {
    as.Date(as.character(df[[date_col]]), format = date_format)
  }
  if (anyNA(df[[date_col]])) {
    warning("Certaines dates n'ont pas pu etre converties (NA).",
            call. = FALSE)
  }

  # Tri et dedoublonnage par date
  df <- df[order(df[[date_col]]), , drop = FALSE]
  df <- df[!duplicated(df[[date_col]]), , drop = FALSE]
  rownames(df) <- NULL

  # Traitement des NA numeriques
  num_cols <- names(df)[vapply(df, is.numeric, logical(1))]
  if (na_action == "drop") {
    df <- df[stats::complete.cases(df), , drop = FALSE]
  } else if (na_action == "interpolate") {
    for (cc in num_cols) {
      v <- df[[cc]]
      if (anyNA(v) && sum(!is.na(v)) >= 2) {
        df[[cc]] <- stats::approx(seq_along(v), v, xout = seq_along(v),
                                  rule = 2)$y
      }
    }
  }
  rownames(df) <- NULL
  df
}
