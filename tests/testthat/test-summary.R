# tests/testthat/test-summary.R

surv_data <- function(n = 100, seed = 42) {
  set.seed(seed)
  data.frame(
    time   = rweibull(n, shape = 1.5, scale = 10),
    status = rbinom(n, 1, 0.7),
    age    = rnorm(n, 60, 10),
    group  = factor(sample(c("A", "B"), n, replace = TRUE))
  )
}

test_that("summary works for linear effects", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ age + group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  expect_no_error(summary(mod))
})


test_that("summary handles smooth terms", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ group + s(age),
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  expect_no_error(summary(mod))
})


