test_that("import_weather_data lit un CSV et convertit les dates", {
  tmp <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(date = c("2023-07-02", "2023-07-01"),
               temp = c(34, 31), rh = c(28, 40),
               wind = c(5, 3), rain = c(0, 0)),
    tmp, row.names = FALSE)
  m <- import_weather_data(tmp)
  expect_s3_class(m$date, "Date")
  expect_equal(nrow(m), 2)
  # tri par date croissante
  expect_true(m$date[1] < m$date[2])
})

test_that("la fusion multi-fichiers conserve les colonnes communes", {
  f1 <- tempfile(fileext = ".csv"); f2 <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(date = "2023-07-01", temp = 30, rh = 40),
                   f1, row.names = FALSE)
  utils::write.csv(data.frame(date = "2023-07-02", temp = 33, rh = 35,
                              extra = 1),
                   f2, row.names = FALSE)
  m <- import_weather_data(c(f1, f2))
  expect_equal(nrow(m), 2)
  expect_false("extra" %in% names(m))
})

test_that("na_action = 'drop' supprime les lignes incompletes", {
  tmp <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(date = c("2023-07-01", "2023-07-02"),
               temp = c(30, NA), rh = c(40, 35)),
    tmp, row.names = FALSE)
  m <- import_weather_data(tmp, na_action = "drop")
  expect_equal(nrow(m), 1)
})
