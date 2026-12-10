# tests/testthat/test-predict.R

surv_data <- function(n = 100, seed = 42) {
  set.seed(seed)
  data.frame(
    time   = rweibull(n, shape = 1.5, scale = 10),
    status = rbinom(n, 1, 0.7),
    age    = rnorm(n, 60, 10),
    group  = factor(sample(c("A", "B"), n, replace = TRUE))
  )
}


test_that("predict returns predictions for new data", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ age + group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  new_dat <- data.frame(
    age = c(50, 70),
    group = factor(c("A", "B"), levels = levels(d$group))
  )

  pred <- predict(mod, newdata = new_dat, type = "parameter")

  expect_true(is.list(pred))
  expect_true(all(c("mu", "sigma") %in% names(pred)))
  expect_length(pred$mu, 2)
  expect_length(pred$sigma, 2)
  expect_true(all(is.finite(pred$mu)))
  expect_true(all(is.finite(pred$sigma)))
})


test_that("predict handles covariate-dependent sigma", {
  d <- surv_data()

  mod <- paramSurv(
    time ~ age,
    sigma.formula = ~ group,
    event = status,
    data = d,
    family = "WEI3",
    verbose = FALSE
  )

  new_dat <- data.frame(
    age = c(60, 60),
    group = factor(c("A", "B"), levels = levels(d$group))
  )

  pred <- predict(mod, newdata = new_dat, type = "parameter")

  expect_length(pred$mu, 2)
  expect_length(pred$sigma, 2)

  # Same age -> same mu
  expect_equal(pred$mu[1], pred$mu[2])

  # Different group -> different sigma
  expect_false(isTRUE(all.equal(pred$sigma[1], pred$sigma[2])))
})
