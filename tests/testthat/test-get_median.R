# tests/testthat/test-get_median.R

surv_data <- function(n = 100, seed = 42) {
  set.seed(seed)
  data.frame(
    time   = rweibull(n, shape = 1.5, scale = 10),
    status = rbinom(n, 1, 0.7),
    age    = rnorm(n, 60, 10),
    group  = factor(sample(c("A", "B"), n, replace = TRUE))
  )
}


test_that("get_median returns expected output", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ age + group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  med <- get_median(
    mod,
    B = 100,
    seed = 123,
    print = FALSE
  )

  expect_true(!is.null(med))
})


test_that("get_median point estimate is independent of simulation settings", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ age + group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  med1 <- get_median(
    mod,
    B = 100,
    seed = 123,
    print = FALSE
  )

  med2 <- get_median(
    mod,
    B = 500,
    seed = 999,
    print = FALSE
  )

  expect_equal(med1$Estimate, med2$Estimate)
})


test_that("get_median is reproducible with fixed seed", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  med1 <- get_median(mod, B = 200, seed = 123, print = FALSE)
  med2 <- get_median(mod, B = 200, seed = 123, print = FALSE)

  expect_equal(med1, med2)
})


