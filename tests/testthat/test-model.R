test_that("train_rf_model + evaluate_model produisent des metriques", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("randomForest")
  skip_if_not_installed("pROC")

  ext <- c(-5, -4.5, 35, 35.5)
  ndvi  <- download_ndvi(ext, source = "simulate", n = 30)
  dem   <- load_dem(ext, source = "simulate", n = 30)
  preds <- c(ndvi, dem[["slope"]])

  set.seed(99)
  pts <- sf::st_as_sf(
    data.frame(lon = runif(40, -5, -4.5), lat = runif(40, 35, 35.5)),
    coords = c("lon", "lat"), crs = 4326)

  rf <- train_rf_model(pts, preds, study_area = ext, ntree = 100)
  expect_s3_class(rf, "ffr_rf")
  expect_true(all(rf$predictors %in% names(preds)))

  ev <- evaluate_model(rf, plot_roc = FALSE)
  expect_true(all(c("metrics", "confusion", "auc") %in% names(ev)))
  expect_true(ev$auc >= 0 && ev$auc <= 1)
  expect_true("accuracy" %in% ev$metrics$metric)

  pr <- predict_fire_risk(rf, preds)
  expect_s4_class(pr, "SpatRaster")
  expect_true("fire_prob" %in% names(pr))
})
