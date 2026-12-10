# tests/testthat/test-coef.R

surv_data <- function(n = 100, seed = 42) {
  set.seed(seed)
  data.frame(
    time   = rweibull(n, shape = 1.5, scale = 10),
    status = rbinom(n, 1, 0.7),
    age    = rnorm(n, 60, 10),
    group  = factor(sample(c("A", "B"), n, replace = TRUE))
  )
}


test_that("coef works for paramSurv objects", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ age + group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  expect_no_error(coef(mod))
})


test_that("coef can extract mu coefficients", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ age + group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  mu_coef <- coef(mod, "mu")

  expect_true(!is.null(mu_coef))
})


test_that("coef can extract sigma coefficients", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ age + group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  sigma_coef <- coef(mod, "sigma")

  expect_true(!is.null(sigma_coef))
})


test_that("coef handles sigma covariates", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ age,
    sigma.formula = ~ group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  mu_coef <- coef(mod, "mu")
  sigma_coef <- coef(mod, "sigma")

  expect_true(!is.null(mu_coef))
  expect_true(!is.null(sigma_coef))
})
