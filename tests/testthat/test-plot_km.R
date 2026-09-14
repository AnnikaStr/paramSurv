# tests/testthat/test-plot_km.R

surv_data <- function(n = 100, seed = 42) {
  set.seed(seed)
  data.frame(
    time   = rweibull(n, shape = 1.5, scale = 10),
    status = rbinom(n, 1, 0.7),
    group  = factor(sample(c("A", "B"), n, replace = TRUE))
  )
}


test_that("plot_km returns a ggplot object", {
  d <- surv_data()

  p <- plot_km(
    time ~ 1,
    event = status,
    data = d
  )

  expect_s3_class(p, "ggplot")
})


test_that("plot_km works with grouping variable", {
  d <- surv_data()

  p <- plot_km(
    time ~ group,
    event = status,
    data = d
  )

  expect_s3_class(p, "ggplot")
})


test_that("plot_km can be customized with ggplot2", {
  d <- surv_data()

  p <- plot_km(
    time ~ group,
    event = status,
    data = d
  )

  p2 <- p + ggplot2::labs(title = NULL)

  expect_s3_class(p2, "ggplot")
  expect_null(p2$labels$title)
})
