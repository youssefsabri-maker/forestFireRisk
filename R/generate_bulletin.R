#' Generer un bulletin automatique de risque d'incendie
#'
#' Produit un bulletin (HTML par defaut, PDF optionnel) resumant le niveau de
#' risque, les zones sensibles, les conditions meteo critiques et des
#' recommandations de prevention.
#'
#' @param risk_level Niveau de risque global (chaine, par ex. "eleve") ou
#'   valeur numerique d'indice.
#' @param sensitive_zones `data.frame` ou vecteur de caracteres decrivant les
#'   zones sensibles.
#' @param critical_weather `data.frame` ou liste des conditions meteo critiques
#'   (temperature, humidite, vent).
#' @param recommendations Vecteur de caracteres : recommandations de
#'   prevention.
#' @param risk_map_png Chemin d'une image de carte de risque a inclure
#'   (optionnel).
#' @param output Chemin du fichier de sortie.
#' @param format `"html"` ou `"pdf"` (le PDF necessite une installation LaTeX).
#' @param title Titre du bulletin.
#' @param date Date du bulletin.
#'
#' @return De maniere invisible, le chemin du fichier genere.
#'
#' @details
#' Le rendu s'appuie sur `rmarkdown` et un modele fourni avec le package
#' (`inst/rmd/bulletin_template.Rmd`). `rmarkdown` doit etre installe ; le
#' format PDF requiert en plus une distribution LaTeX (par ex. tinytex).
#'
#' @examples
#' \donttest{
#' generate_bulletin(
#'   risk_level = "eleve",
#'   sensitive_zones = c("Massif nord", "Versant sud-ouest"),
#'   critical_weather = data.frame(variable = c("Temperature", "Humidite",
#'                                              "Vent"),
#'                                 valeur = c("38 C", "18 %", "7 m/s")),
#'   recommendations = c("Interdire les feux de plein air",
#'                       "Renforcer la surveillance"),
#'   output = tempfile(fileext = ".html"))
#' }
#'
#' @export
generate_bulletin <- function(risk_level,
                              sensitive_zones = NULL,
                              critical_weather = NULL,
                              recommendations = NULL,
                              risk_map_png = NULL,
                              output = "bulletin_incendie.html",
                              format = c("html", "pdf"),
                              title = "Bulletin de risque d'incendie",
                              date = Sys.Date()) {
  format <- match.arg(format)
  .require_pkg("rmarkdown", "la generation du bulletin")

  template <- system.file("rmd", "bulletin_template.Rmd",
                          package = "forestFireRisk")
  if (template == "") {
    stop("Modele de bulletin introuvable. Reinstallez le package.",
         call. = FALSE)
  }

  out_format <- if (format == "pdf") "pdf_document" else "html_document"
  params <- list(
    title = title, date = as.character(date), risk_level = risk_level,
    sensitive_zones = sensitive_zones, critical_weather = critical_weather,
    recommendations = recommendations, risk_map_png = risk_map_png
  )

  rmarkdown::render(
    input = template,
    output_format = out_format,
    output_file = normalizePath(output, mustWork = FALSE),
    params = params,
    envir = new.env(parent = globalenv()),
    quiet = TRUE
  )
  invisible(output)
}
