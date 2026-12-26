test_that("fit_detmodel predicts only habitats retained after truncation", {
  observations <- data.frame(
    scientificName = "deer",
    radius = c(3.8 * sqrt(-2 * log(seq(0.1, 0.99, length.out = 96))), 15),
    habitat = factor(c(rep(c("wood", "grass"), 48), "marsh"))
  )
  fit <- function(dat) {
    package <- list(data = list(observations = dat))
    fit_detmodel(radius ~ habitat, package, species = "deer",
                 truncation = 10, key = "hn", adjustment = NULL)
  }

  # The only marsh observation lies beyond the 10 m cutoff.
  expected <- fit(droplevels(subset(observations, radius <= 10)))
  actual <- fit(observations)
  expect_equal(actual$edd, expected$edd)
  expect_equal(actual$proportion_used, 96 / 97)
})
