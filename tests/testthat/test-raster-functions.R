test_that("download_ndvi simule une couche dans la plage NDVI", {
  skip_if_not_installed("terra")
  ndvi <- download_ndvi(c(-5, -4.5, 35, 35.5), source = "simulate", n = 30)
  expect_s4_class(ndvi, "SpatRaster")
  expect_equal(names(ndvi), "ndvi")
  vals <- terra::values(ndvi)
  expect_true(min(vals, na.rm = TRUE) >= -0.1)
  expect_true(max(vals, na.rm = TRUE) <= 1)
})

test_that("load_dem renvoie elevation et slope", {
  skip_if_not_installed("terra")
  dem <- load_dem(c(-5, -4.5, 35, 35.5), source = "simulate", n = 30)
  expect_setequal(names(dem), c("elevation", "slope"))
})

test_that("calculate_risk_index renvoie score et classes", {
  skip_if_not_installed("terra")
  ext <- c(-5, -4.5, 35, 35.5)
  ndvi <- download_ndvi(ext, source = "simulate", n = 30)
  dem  <- load_dem(ext, source = "simulate", n = 30)
  lc   <- load_landcover(ext, source = "simulate", n = 30)
  risk <- calculate_risk_index(fwi = 70, ndvi = ndvi,
                               slope = dem[["slope"]], landcover = lc)
  expect_setequal(names(risk), c("risk_score", "risk_class"))
  sc <- terra::values(risk[["risk_score"]])
  expect_true(all(sc >= 0 & sc <= 1, na.rm = TRUE))
})
