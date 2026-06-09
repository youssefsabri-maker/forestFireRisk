
<!-- README.md est genere a partir de README.Rmd. Editez README.Rmd puis lancez devtools::build_readme() -->

# forestFireRisk

> Cartographie du risque d’incendie de foret en milieu mediterraneen

`forestFireRisk` est un package R qui estime, cartographie et suit le
risque d’incendie de foret a partir de donnees meteo, de couches raster
environnementales (NDVI, occupation du sol, relief) et d’historiques
d’incendies. Il fournit un indice meteorologique simplifie, un modele de
classification Random Forest (presence / pseudo-absence) et des sorties
cartographiques.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("USERNAME/forestFireRisk", build_vignettes = TRUE)
```

Dependances systeme : GDAL / PROJ / GEOS (pour `terra` et `sf`).

## Workflow

``` r
library(forestFireRisk)

ext <- c(-5.2, -4.6, 34.9, 35.4)

# 1. Indice meteo simplifie
meteo <- data.frame(
  date = seq(as.Date("2023-06-01"), by = "day", length.out = 60),
  temp = runif(60, 26, 40), rh = runif(60, 15, 55),
  wind = runif(60, 1, 8), rain = c(rep(0, 50), 8, rep(0, 9)))
meteo <- calc_simple_fwi(meteo)

# 2. Couches environnementales
ndvi <- download_ndvi(ext, source = "simulate", n = 50)
dem  <- load_dem(ext, source = "simulate", n = 50)
lc   <- load_landcover(ext, source = "simulate", n = 50)

# 3. Indice de risque composite
risk <- calculate_risk_index(fwi = tail(meteo$fwi, 1), ndvi = ndvi,
                             slope = dem[["slope"]], landcover = lc)
```

``` r
plot_risk_map(risk[["risk_score"]], title = "Indice de risque composite")
```

<img src="man/figures/README-carte-risque-1.png" alt="Carte de risque composite" width="100%" />

## Fonctions principales

| Fonction | Role |
|----|----|
| `import_weather_data()` | Import meteo (CSV/Excel), fusion, dates, NA |
| `calc_simple_fwi()` | Indice FWI simplifie + classes de risque |
| `import_fire_history()` | Import historique d’incendies vers `sf` |
| `download_ndvi()` | Couche NDVI (locale ou simulee) |
| `load_landcover()` | Occupation du sol + reclassification |
| `load_dem()` | Relief + calcul de pente |
| `calculate_risk_index()` | Indice de risque composite raster |
| `train_rf_model()` | Random Forest presence / pseudo-absence |
| `evaluate_model()` | Accuracy, AUC, ROC, matrice de confusion |
| `predict_fire_risk()` | Prediction spatiale + export GeoTIFF |
| `plot_risk_map()` | Cartographie (PNG/PDF) |
| `animate_fire_risk()` | Animation GIF temporelle |
| `generate_bulletin()` | Bulletin automatique HTML/PDF |
| `calc_vif()` | Elimination de la multicolinearite (VIF stepwise) |
| `summarize_risk()` | Resume statistique spatial du risque |

## Donnees d’exemple

Le package fournit `weather_example`, `fire_history_example` et
`study_area_example`, ainsi que des rasters dans `inst/extdata/`. Pour
les (re)generer : `source("data-raw/make_example_data.R")`.

## Avertissement

L’indice FWI implemente est une **version simplifiee et pedagogique**,
inspiree de la logique du Fire Weather Index canadien (Van Wagner, 1987)
mais distincte de l’indice officiel. A ne pas utiliser en contexte
operationnel.

## Licence

MIT (c) 2026 Youssef Sabri.
