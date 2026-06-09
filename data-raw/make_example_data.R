# =============================================================================
# Generation des donnees d'exemple du package forestFireRisk
# -----------------------------------------------------------------------------
# A executer UNE FOIS dans R, a la racine du package :
#     source("data-raw/make_example_data.R")
#
# Ce script cree :
#   - data/weather_example.rda
#   - data/fire_history_example.rda
#   - data/study_area_example.rda
#   - inst/extdata/ndvi_example.tif
#   - inst/extdata/dem_example.tif
#   - inst/extdata/landcover_example.tif
# =============================================================================

library(terra)
library(sf)
# usethis facilite l'ecriture des .rda mais reste optionnel
has_usethis <- requireNamespace("usethis", quietly = TRUE)

set.seed(2024)

# ---- Zone d'etude : petite emprise mediterraneenne (nord du Maroc) ----------
xmin <- -5.2; xmax <- -4.6; ymin <- 34.9; ymax <- 35.4
ext_vec <- c(xmin, xmax, ymin, ymax)
n_grid  <- 80

study_area_example <- st_as_sf(
  st_as_sfc(st_bbox(c(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                    crs = st_crs(4326)))
)
study_area_example$name <- "Zone d'etude d'exemple"

# ---- Meteo journaliere simulee (1 an) ---------------------------------------
dates <- seq(as.Date("2023-01-01"), as.Date("2023-12-31"), by = "day")
doy   <- as.integer(format(dates, "%j"))
# Saisonnalite mediterraneenne : ete chaud et sec
season <- sin((doy - 100) / 365 * 2 * pi)
weather_example <- data.frame(
  date = dates,
  temp = round(22 + 10 * season + rnorm(length(dates), 0, 2.5), 1),
  rh   = round(pmin(95, pmax(10, 55 - 25 * season + rnorm(length(dates), 0, 8))), 0),
  wind = round(pmax(0, 3 + rgamma(length(dates), shape = 2, scale = 1)), 1),
  rain = round(pmax(0, ifelse(season < 0,
                              rgamma(length(dates), shape = 0.7, scale = 5), 0)), 1)
)

# ---- Couches raster simulees ------------------------------------------------
make_field <- function(seed, w = 9) {
  set.seed(seed)
  r <- rast(ext(ext_vec), nrows = n_grid, ncols = n_grid, crs = "EPSG:4326")
  values(r) <- rnorm(ncell(r))
  focal(r, w = w, fun = mean, na.rm = TRUE, expand = TRUE)
}
norm01 <- function(r) {
  mm <- minmax(r)
  (r - mm[1, 1]) / (mm[2, 1] - mm[1, 1])
}

ndvi <- norm01(make_field(1)) * 0.8 + 0.05
names(ndvi) <- "ndvi"

dem <- norm01(make_field(2)) * 1800 + 100
names(dem) <- "elevation"

lc_base <- make_field(3, w = 11)
vals_lc <- values(lc_base)[, 1]
qs <- as.numeric(quantile(vals_lc, probs = c(.35, .6, .8, .92), na.rm = TRUE))
br <- c(-Inf, qs, Inf)
landcover <- classify(lc_base, cbind(br[-length(br)], br[-1], 1:5))
names(landcover) <- "landcover"

dir.create("inst/extdata", recursive = TRUE, showWarnings = FALSE)
writeRaster(ndvi,      "inst/extdata/ndvi_example.tif",      overwrite = TRUE)
writeRaster(dem,       "inst/extdata/dem_example.tif",       overwrite = TRUE)
writeRaster(landcover, "inst/extdata/landcover_example.tif", overwrite = TRUE)

# ---- Historique d'incendies simule (presences correlees au risque) ----------
slope <- terrain(dem, v = "slope", unit = "degrees")
veg_dry <- 1 - norm01(ndvi)
risk_proxy <- norm01(0.5 * veg_dry + 0.3 * norm01(slope) +
                       0.2 * (landcover %in% c(1, 2)))
# Tirage de points proportionnel au proxy de risque
cells <- spatSample(risk_proxy, size = 120, method = "weights",
                    as.points = TRUE, na.rm = TRUE)
xy <- crds(cells)
fire_history_example <- st_as_sf(
  data.frame(
    date = sample(dates[season > 0.3], nrow(xy), replace = TRUE),
    area_ha = round(rgamma(nrow(xy), shape = 1.2, scale = 8), 1),
    lon = xy[, 1], lat = xy[, 2]
  ),
  coords = c("lon", "lat"), crs = 4326
)

# ---- Sauvegarde des objets --------------------------------------------------
if (has_usethis) {
  usethis::use_data(weather_example, overwrite = TRUE)
  usethis::use_data(fire_history_example, overwrite = TRUE)
  usethis::use_data(study_area_example, overwrite = TRUE)
} else {
  dir.create("data", showWarnings = FALSE)
  save(weather_example,      file = "data/weather_example.rda",      compress = "xz")
  save(fire_history_example, file = "data/fire_history_example.rda", compress = "xz")
  save(study_area_example,   file = "data/study_area_example.rda",   compress = "xz")
}

message("Donnees d'exemple generees avec succes.")
