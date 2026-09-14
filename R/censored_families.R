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

  # Create an environment in which cens() can find the family by name
  cens_env <- new.env(
    parent = environment(gamlss.cens::cens)
  )

  assign(
    family,
    family_fun,
    envir = cens_env
  )

  # Work with a local copy of cens() whose enclosing environment
  # contains the requested family
  cens_fun <- gamlss.cens::cens
  environment(cens_fun) <- cens_env

  family_fun_cens <- cens_fun(
    family,
    type = "right",
    local = FALSE
  )

  family_fun_cens()

}
