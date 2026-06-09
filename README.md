
<!-- README.md est genere a partir de README.Rmd. Ne pas editer README.md directement. -->

# forestFireRisk <img src="man/figures/logo.png" align="right" height="80" style="display:none"/>

> Cartographie du risque d’incendie de foret en milieu mediterraneen —
> package R

[![Licence:
MIT](https://img.shields.io/badge/Licence-MIT-yellow.svg)](LICENSE.md)
[![R](https://img.shields.io/badge/R-%3E%3D%204.1-blue)](https://cran.r-project.org/)
[![Fonctions](https://img.shields.io/badge/Fonctions-15-green)]()

`forestFireRisk` estime, cartographie et suit le risque d’incendie de
foret a partir de donnees meteo, de couches raster environnementales
(NDVI, occupation du sol, relief) et d’historiques d’incendies. Il
fournit un indice meteorologique simplifie (FWI), un modele Random
Forest presence/pseudo-absence et plusieurs sorties cartographiques.

------------------------------------------------------------------------

## Installation

``` r
# install.packages("remotes")
remotes::install_github("youssefsabri-maker/forestFireRisk", build_vignettes = TRUE)
```

------------------------------------------------------------------------

## Resultats : workflow complet

### Indice FWI journalier (Fire Weather Index)

``` r
pal <- c(faible   = "#2ECC71",
         modere   = "#F39C12",
         eleve    = "#E74C3C",
         extreme  = "#8E44AD")

plot(meteo$date, meteo$fwi, type = "n",
     xlab = "Date", ylab = "FWI (0 - 100)",
     main = "Indice de risque meteorologique journalier (FWI simplifie)",
     ylim = c(0, 105), las = 1)
grid(col = "grey90", lty = 1)
for (cls in levels(meteo$fwi_class)) {
  idx <- which(meteo$fwi_class == cls)
  points(meteo$date[idx], meteo$fwi[idx],
         col = pal[cls], pch = 19, cex = .7)
}
lines(meteo$date, meteo$fwi, col = "grey40", lwd = 1.2)
abline(h = c(25, 50, 75), lty = 2, col = "grey60")
legend("topleft", legend = names(pal), col = pal, pch = 19,
       pt.cex = 1.2, bty = "n", title = "Classe de risque")
```

<img src="man/figures/README-fwi-plot-1.png" alt="Evolution du FWI sur 6 mois" width="100%" />

### Carte de risque composite

``` r
plot_risk_map(risk[["risk_score"]],
              title = "Indice de risque composite\n(FWI + NDVI + Pente + Occupation du sol)")
```

<img src="man/figures/README-carte-risque-1.png" alt="Carte du risque d'incendie composite" width="100%" />

### Probabilite d’incendie (Random Forest)

``` r
plot_risk_map(prob[["fire_prob"]],
              title = "Probabilite d'incendie predite\n(Random Forest — presence/pseudo-absence)",
              fire_points = pts)
```

<img src="man/figures/README-carte-proba-1.png" alt="Probabilite d'incendie predite par Random Forest" width="100%" />

### Performance du modele

``` r
pROC::plot.roc(ev$roc, col = "#E74C3C", lwd = 2.5,
               main = sprintf("Courbe ROC  —  AUC = %.3f", ev$auc),
               print.auc = FALSE, legacy.axes = TRUE)
abline(a = 0, b = 1, lty = 2, col = "grey60")
```

<img src="man/figures/README-performance-1.png" alt="Courbe ROC du modele Random Forest" width="100%" />

| Metrique    | Valeur |
|:------------|-------:|
| accuracy    |  0.517 |
| precision   |  0.500 |
| recall      |  0.357 |
| specificity |  0.667 |
| f1          |  0.417 |
| auc         |  0.548 |

Metriques de classification (seuil = 0.5)

### Resume spatial du risque

| Classe | Cellules | Proportion | Superficie (deg2) |
|:-------|---------:|-----------:|------------------:|
| faible |      893 |      0.265 |            0.0744 |
| moyen  |     1701 |      0.506 |            0.1418 |
| eleve  |      770 |      0.229 |            0.0642 |

Repartition spatiale du risque d’incendie

------------------------------------------------------------------------

## Fonctions principales

| Fonction                 | Role                                            |
|--------------------------|-------------------------------------------------|
| `import_weather_data()`  | Import meteo (CSV/Excel), fusion, dates, NA     |
| `calc_simple_fwi()`      | Indice FWI simplifie + classes de risque        |
| `import_fire_history()`  | Import historique d’incendies (EFFIS) vers `sf` |
| `download_ndvi()`        | Couche NDVI — MODIS MOD13Q1 / Sentinel-2        |
| `load_landcover()`       | Occupation du sol — ESA WorldCover / Corine     |
| `load_dem()`             | Relief + pente — SRTM via `geodata`             |
| `calculate_risk_index()` | Indice de risque composite raster               |
| `train_rf_model()`       | Random Forest presence / pseudo-absence         |
| `evaluate_model()`       | Accuracy, AUC, ROC, matrice de confusion        |
| `predict_fire_risk()`    | Prediction spatiale + export GeoTIFF            |
| `plot_risk_map()`        | Cartographie (PNG/PDF)                          |
| `animate_fire_risk()`    | Animation GIF temporelle                        |
| `generate_bulletin()`    | Bulletin automatique HTML/PDF                   |
| `calc_vif()`             | Elimination multicolinearite (VIF stepwise)     |
| `summarize_risk()`       | Resume statistique spatial du risque            |

## Donnees d’exemple

Trois jeux de donnees simules sont fournis : `weather_example`,
`fire_history_example`, `study_area_example`, ainsi que des rasters
(`ndvi_example.tif`, `dem_example.tif`, `landcover_example.tif`) dans
`inst/extdata/`. Pour les regenerer :

``` r
source("data-raw/make_example_data.R")
```

## Sources de donnees

| Couche | Source | Lien |
|----|----|----|
| NDVI | MODIS MOD13Q1 / Sentinel-2 | [NASA LP DAAC](https://lpdaac.usgs.gov/products/mod13q1v061/) |
| Occupation du sol | ESA WorldCover 10m | [esa-worldcover.org](https://esa-worldcover.org) |
| Relief (MNT) | SRTM 90m | [CGIAR-CSI](https://srtm.csi.cgiar.org) |
| Historique incendies | EFFIS — JRC | [effis.jrc.ec.europa.eu](https://effis.jrc.ec.europa.eu) |

## Avertissement

L’indice FWI implemente est une **version simplifiee et pedagogique**,
inspiree de Van Wagner (1987), distincte de l’indice officiel CFFDRS. Ne
pas utiliser en contexte operationnel.

## Licence

MIT (c) 2026 Youssef Sabri.
