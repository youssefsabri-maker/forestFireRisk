#' Donnees meteo journalieres d'exemple
#'
#' Serie meteo journaliere simulee sur une annee, pour la zone d'etude
#' d'exemple. Utilisable directement avec `calc_simple_fwi()`.
#'
#' @format Un `data.frame` de 365 lignes et 5 colonnes :
#' * `date` : Date journaliere (`Date`).
#' * `temp` : Temperature moyenne (deg C).
#' * `rh` : Humidite relative (%).
#' * `wind` : Vitesse du vent (m/s).
#' * `rain` : Precipitations journalieres (mm).
#' @source Donnees simulees (voir `data-raw/make_example_data.R`).
"weather_example"

#' Historique d'incendies d'exemple
#'
#' Points d'incendie simules dans la zone d'etude d'exemple, sous forme
#' d'objet spatial.
#'
#' @format Un objet `sf` de points (CRS EPSG:4326) avec les colonnes :
#' * `date` : Date de l'incendie (`Date`).
#' * `area_ha` : Surface brulee (hectares).
#' * `geometry` : Geometrie POINT.
#' @source Donnees simulees (voir `data-raw/make_example_data.R`).
"fire_history_example"

#' Zone d'etude d'exemple
#'
#' Polygone delimitant la zone d'etude d'exemple (Mediterranee, nord du Maroc).
#'
#' @format Un objet `sf` a une ligne (polygone, CRS EPSG:4326).
#' @source Donnees simulees (voir `data-raw/make_example_data.R`).
"study_area_example"
