# tests/testthat/test-paramSurv.R

surv_data <- function(n = 100, seed = 42) {
  set.seed(seed)
  data.frame(
    time   = rweibull(n, shape = 1.5, scale = 10),
    status = rbinom(n, 1, 0.7),
    age    = rnorm(n, 60, 10),
    group  = factor(sample(c("A", "B"), n, replace = TRUE))
  )
}


test_that("paramSurv returns expected object structure", {
  d <- surv_data()

  mod <- suppressMessages(
    paramSurv(
      time ~ age + group,
      event = status,
      data = d,
      verbose = FALSE
    )
  )

  expect_s3_class(mod, "paramSurv")
  expect_equal(mod$n, nrow(d))
  expect_true(is.character(mod$best_family))
  expect_true(is.character(mod$best_name))
  expect_true(is.finite(mod$best_ic))
  expect_true(is.numeric(mod$pct_censored))
  expect_true(!is.null(mod$best_model))
})


test_that("event can be supplied as column name or vector", {
  d <- surv_data()

  mod1 <- suppressMessages(
    paramSurv(
      time ~ age,
      event = status,
      data = d,
      family = "WEI3",
      verbose = FALSE
    )
  )

  mod2 <- suppressMessages(
    paramSurv(
      time ~ age,
      event = d$status,
      data = d,
      family = "WEI3",
      verbose = FALSE
    )
  )

  expect_equal(mod1$best_family, mod2$best_family)
  expect_equal(coef(mod1$best_model), coef(mod2$best_model))
})


test_that("single family skips automatic selection", {
  d <- surv_data()

  mod <- suppressMessages(
    paramSurv(
      time ~ age,
      event = status,
      data = d,
      family = "WEI3",
      verbose = FALSE
    )
  )

  expect_equal(mod$best_family, "WEI3")
  expect_equal(mod$best_name, "Weibull")
  expect_true(is.na(mod$best_ic))
  expect_null(mod$ic_table)
})


test_that("BIC can be used for family selection", {
  d <- surv_data()

  mod <- suppressMessages(
    paramSurv(
      time ~ 1,
      event = status,
      data = d,
      ic = "BIC",
      verbose = FALSE
    )
  )

  expect_equal(mod$ic, "BIC")
  expect_true(is.finite(mod$best_ic))
  expect_true(!is.null(mod$ic_table))
})


test_that("sigma covariates can be specified separately", {
  d <- surv_data()

  mod <- suppressMessages(
    paramSurv(
      time ~ age,
      sigma.formula = ~ group,
      event = status,
      data = d,
      family = "WEI3",
      verbose = FALSE
    )
  )

  expect_equal(mod$mu_formula, "age")
  expect_equal(mod$sigma_formula, "group")
})


test_that("pipe syntax can be used for sigma model", {
  d <- surv_data()

  mod <- suppressMessages(
    paramSurv(
      time ~ age | group,
      event = status,
      data = d,
      family = "WEI3",
      verbose = FALSE
    )
  )

  expect_equal(mod$mu_formula, "age")
  expect_equal(mod$sigma_formula, "group")
})


test_that("invalid input generates informative errors", {
  d <- surv_data()

  expect_error(
    paramSurv(
      ~ age,
      event = status,
      data = d,
      verbose = FALSE
    ),
    "two-sided formula"
  )

  expect_error(
    paramSurv(
      time ~ age + sex,
      event = status,
      data = d,
      verbose = FALSE
    ),
    "not found"
  )

  d_bad_time <- d
  d_bad_time$time[1] <- -1

  expect_error(
    paramSurv(
      time ~ 1,
      event = status,
      data = d_bad_time,
      verbose = FALSE
    ),
    "strictly positive"
  )

  d_bad_status <- d
  d_bad_status$status[1] <- 2

  expect_error(
    paramSurv(
      time ~ 1,
      event = status,
      data = d_bad_status,
      verbose = FALSE
    ),
    "0.*1"
  )
})


test_that("all-censored data are rejected", {
  d <- surv_data()
  d$status <- 0

  expect_error(
    paramSurv(
      time ~ 1,
      event = status,
      data = d,
      verbose = FALSE
    ),
    "No events observed"
  )
})


test_that("unknown family is rejected", {
  d <- surv_data()

  expect_error(
    paramSurv(
      time ~ 1,
      event = status,
      data = d,
      family = "UNKNOWN",
      verbose = FALSE
    ),
    "Unknown family"
  )
})


test_that("subset of candidate families can be used", {
  d <- surv_data()

  mod <- suppressMessages(
    paramSurv(
      time ~ 1,
      event = status,
      data = d,
      family = c("WEI3", "LOGNO2"),
      verbose = FALSE
    )
  )

  expect_true(mod$best_family %in% c("WEI3", "LOGNO2"))
  expect_equal(sort(names(mod$ic_table)),
               sort(c("WEI3", "LOGNO2")))
})



