#' Calcul d'un Fire Weather Index simplifie
#'
#' Calcule un indice meteorologique journalier de risque d'incendie a partir
#' de la temperature, de l'humidite relative, du vent et de la pluie, puis
#' classe chaque journee en niveaux de risque.
#'
#' @param weather `data.frame` meteo (par exemple issu de
#'   `import_weather_data()`), trie par date.
#' @param temp_col,rh_col,wind_col,rain_col,date_col Noms des colonnes de
#'   temperature (deg C), humidite relative (\%), vent (m/s), pluie (mm) et
#'   date.
#' @param drought_decay Coefficient de persistance de la secheresse entre deux
#'   jours (0 a 1). Plus il est proche de 1, plus la secheresse accumulee
#'   persiste.
#' @param rain_threshold Pluie (mm) au-dela de laquelle l'effet d'extinction
#'   de la secheresse devient fort.
#' @param wind_ref Vitesse de vent (m/s) de reference pour l'amplification du
#'   risque.
#' @param scale Methode de normalisation de l'indice : `"series"` (min-max sur
#'   la serie fournie) ou `"fixed"` (bornes fixes 0 a 30).
#' @param breaks Bornes des 4 classes de risque sur l'indice normalise `[0, 100]`.
#' @param labels Etiquettes des 4 classes.
#'
#' @return Le `data.frame` d'entree augmente de deux colonnes :
#'   `fwi` (indice normalise 0 a 100) et `fwi_class` (facteur ordonne).
#'
#' @details
#' La logique combine trois composantes :
#' une **secheresse du combustible** issue de la temperature et de l'humidite,
#' accumulee dans le temps et attenuee par la pluie ; un **facteur vent** qui
#' amplifie le risque ; puis une normalisation et une classification.
#' Il s'agit d'un indice **pedagogique et simplifie**, distinct du FWI officiel
#' (Van Wagner, 1987).
#'
#' @examples
#' w <- data.frame(
#'   date = seq(as.Date("2023-07-01"), by = "day", length.out = 10),
#'   temp = c(30, 32, 35, 36, 38, 34, 22, 24, 33, 37),
#'   rh   = c(45, 38, 30, 25, 20, 35, 70, 65, 32, 22),
#'   wind = c(2, 3, 4, 5, 6, 3, 1, 2, 4, 7),
#'   rain = c(0, 0, 0, 0, 0, 0, 12, 3, 0, 0))
#' res <- calc_simple_fwi(w)
#' res[, c("date", "fwi", "fwi_class")]
#'
#' @references Van Wagner, C. E. (1987). Forestry Technical Report 35, CFS.
#' @export
calc_simple_fwi <- function(weather,
                            temp_col = "temp", rh_col = "rh",
                            wind_col = "wind", rain_col = "rain",
                            date_col = "date",
                            drought_decay = 0.90,
                            rain_threshold = 3,
                            wind_ref = 10,
                            scale = c("series", "fixed"),
                            breaks = c(0, 25, 50, 75, 100),
                            labels = c("faible", "modere", "eleve", "extreme")) {
  scale <- match.arg(scale)
  stopifnot(is.data.frame(weather))
  for (cc in c(temp_col, rh_col, wind_col, rain_col)) {
    if (!cc %in% names(weather)) {
      stop("Colonne manquante : '", cc, "'.", call. = FALSE)
    }
  }
  if (date_col %in% names(weather)) {
    weather <- weather[order(weather[[date_col]]), , drop = FALSE]
  }

  temp <- as.numeric(weather[[temp_col]])
  rh   <- as.numeric(weather[[rh_col]])
  wind <- as.numeric(weather[[wind_col]])
  rain <- as.numeric(weather[[rain_col]])
  n <- nrow(weather)

  # 1. Secheresse journaliere du combustible (temperature + air sec)
  temp_effect <- pmax(0, temp) / 30          # ~1 a 30 deg C
  hum_effect  <- pmax(0, (100 - rh)) / 100   # ~1 quand l'air est tres sec
  dryness_daily <- temp_effect * hum_effect

  # 2. Accumulation de la secheresse, attenuee par la pluie
  rain_factor <- exp(-rain / rain_threshold) # ~1 sans pluie, -> 0 si forte pluie
  dc <- numeric(n)
  dc[1] <- dryness_daily[1]
  if (n > 1) {
    for (t in 2:n) {
      dc[t] <- (dc[t - 1] * drought_decay + dryness_daily[t]) * rain_factor[t]
    }
  }

  # 3. Amplification par le vent
  wind_factor <- 1 + pmax(0, wind) / wind_ref
  fwi_raw <- dc * wind_factor

  # 4. Normalisation 0-100
  fwi <- if (scale == "fixed") {
    .normalize01(fwi_raw, lo = 0, hi = 30) * 100
  } else {
    .normalize01(fwi_raw) * 100
  }

  # 5. Classification
  fwi_class <- .classify_risk(fwi, breaks = breaks, labels = labels)

  weather$fwi <- round(fwi, 2)
  weather$fwi_class <- fwi_class
  weather
}
