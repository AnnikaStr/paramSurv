.make_censored_family <- function(family) {

  # Find original family function
  family_env <- if (
    exists(
      family,
      envir = asNamespace("easySurv"),
      inherits = FALSE
    )
  ) {
    asNamespace("easySurv")
  } else {
    asNamespace("gamlss.dist")
  }

  family_fun <- get(
    family,
    envir = family_env,
    inherits = FALSE
  )

  # Create right-censored family using gamlss2
  gamlss2::censor_family(family_fun)
}
