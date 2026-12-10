.add_quantile_function <- function(model, family) {

  family_env <- if (
    exists(
      paste0("q", family),
      envir = asNamespace("paramSurv"),
      inherits = FALSE
    )
  ) {
    asNamespace("paramSurv")
  } else {
    asNamespace("gamlss.dist")
  }

  q_fun <- get(
    paste0("q", family),
    envir = family_env,
    inherits = FALSE
  )

  model$family$quantile <- function(p, par, ...) {
    do.call(
      q_fun,
      c(
        list(p = p),
        par,
        list(...)
      )
    )
  }

  model
}
