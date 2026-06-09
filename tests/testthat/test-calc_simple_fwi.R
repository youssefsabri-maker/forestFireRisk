test_that("calc_simple_fwi renvoie un indice 0-100 et 4 classes", {
  w <- data.frame(
    date = seq(as.Date("2023-07-01"), by = "day", length.out = 20),
    temp = runif(20, 20, 40),
    rh   = runif(20, 15, 80),
    wind = runif(20, 0, 8),
    rain = c(rep(0, 15), 10, 0, 5, 0, 0)
  )
  res <- calc_simple_fwi(w)
  expect_true(all(c("fwi", "fwi_class") %in% names(res)))
  expect_true(all(res$fwi >= 0 & res$fwi <= 100))
  expect_s3_class(res$fwi_class, "factor")
  expect_setequal(levels(res$fwi_class),
                  c("faible", "modere", "eleve", "extreme"))
  expect_equal(nrow(res), nrow(w))
})

test_that("la pluie reduit l'indice de secheresse accumule", {
  base <- data.frame(
    date = seq(as.Date("2023-07-01"), by = "day", length.out = 10),
    temp = rep(38, 10), rh = rep(20, 10), wind = rep(2, 10), rain = rep(0, 10)
  )
  rainy <- base; rainy$rain[8:10] <- 40
  fwi_dry  <- calc_simple_fwi(base,  scale = "fixed")$fwi
  fwi_rain <- calc_simple_fwi(rainy, scale = "fixed")$fwi
  expect_lt(tail(fwi_rain, 1), tail(fwi_dry, 1))
})

test_that("colonne manquante leve une erreur", {
  expect_error(calc_simple_fwi(data.frame(temp = 1, rh = 1, wind = 1)),
               "manquante")
})
