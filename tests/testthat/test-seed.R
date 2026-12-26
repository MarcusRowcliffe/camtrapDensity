library(testthat)

context("seeding")

test_that("get_trap_rate is reproducible with seed", {
  tr <- data.frame(locationName=c('A','B','C'),
                   latitude=c(0,0,0), longitude=c(0,0,0),
                   n=c(3,2,5), effort=c(10,4.55,19.4), effort_unit='day')
  r1 <- get_trap_rate(tr, reps=100, seed=42)
  r2 <- get_trap_rate(tr, reps=100, seed=42)
  expect_equal(r1, r2)
})

test_that("get_trap_rate resamples a one-location stratum within itself", {
  tr <- data.frame(stratumID = c("woods", "woods", "grassland"),
                   n = c(1, 2, 6), effort = c(5, 10, 10), effort_unit = "day")
  strata <- data.frame(stratumID = c("woods", "grassland"), area = c(1, 3))

  # Rates are 0.2 and 0.6 in every resample.
  rate <- get_trap_rate(tr, strata, reps = 100, seed = 42)
  expect_equal(rate$estimate, 0.5)
  expect_equal(rate$se, 0)
  expect_equal(c(rate$lcl95, rate$ucl95), c(0.5, 0.5))
})

test_that("get_trap_rate handles equal-sized strata in a tibble", {
  tr <- tibble::tibble(stratumID = c("a", "b", "a", "b"),
                       n = 1:4, effort = 10, effort_unit = "day")
  strata <- data.frame(stratumID = c("a", "b"), area = c(1, 2))

  rate <- get_trap_rate(tr, strata, reps = 100, seed = 42)
  expect_equal(rate$estimate, (0.2 + 2 * 0.3) / 3)
  expect_equal(rate, get_trap_rate(as.data.frame(tr), strata, reps = 100, seed = 42))
})
