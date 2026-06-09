#' forestFireRisk : cartographie du risque d'incendie de foret
#'
#' Le package `forestFireRisk` rassemble un ensemble d'outils permettant
#' d'estimer, de cartographier et de suivre le risque d'incendie de foret en
#' milieu mediterraneen. Le workflow type est le suivant :
#'
#' 1. Import des donnees meteo journalieres (`import_weather_data()`).
#' 2. Calcul d'un indice meteorologique simplifie (`calc_simple_fwi()`).
#' 3. Chargement des couches environnementales : NDVI (`download_ndvi()`),
#'    occupation du sol (`load_landcover()`), relief (`load_dem()`).
#' 4. Calcul d'un indice de risque composite (`calculate_risk_index()`).
#' 5. Apprentissage d'un modele Random Forest presence / pseudo-absence
#'    (`train_rf_model()`) et evaluation (`evaluate_model()`).
#' 6. Prediction spatiale (`predict_fire_risk()`), cartographie
#'    (`plot_risk_map()`), animation (`animate_fire_risk()`) et bulletin
#'    automatique (`generate_bulletin()`).
#'
#' L'indice FWI implemente ici est une **version simplifiee et pedagogique**,
#' inspiree de la logique du Fire Weather Index canadien (Van Wagner, 1987)
#' mais distincte de l'indice officiel. Il ne doit pas etre utilise en
#' contexte operationnel.
#'
#' @references
#' Van Wagner, C. E. (1987). Development and structure of the Canadian Forest
#' Fire Weather Index System. Forestry Technical Report 35, Canadian Forestry
#' Service, Ottawa.
#'
#' @keywords internal
"_PACKAGE"
