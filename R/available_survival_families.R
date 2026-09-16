#' Available Survival Families
#'
#' Returns a named list of survival distributions available for fitting.
#'
#' @examples
#' available_survival_families()
#'
#' @importFrom gamlss.dist WEI3 LOGNO2 LOGLO GA IG BCTo GIG
#' @export
available_survival_families <- function() {
  list(
    "Weibull"               = "WEI3",
    "Log-Normal"            = "LOGNO2",
    "Log-Logistic"          = "LOGLO",
    "Gamma"                 = "GA",
    "Inverse Gaussian"      = "IG",
    "Box-Cox-t"             = "BCTo",
    "Gen. Inverse Gaussian" = "GIG"
  )
}

.normalize_family_code <- function(family) {
  ifelse(family == "LOGLO", "LO", family)
}
