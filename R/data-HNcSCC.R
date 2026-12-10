#' Simulated head and neck cutaneous squamous cell carcinoma data
#'
#' A simulated dataset representing patients with head and neck cutaneous
#' squamous cell carcinoma (HNcSCC), used to illustrate multivariable
#' parametric survival modelling with \code{paramSurv}.
#'
#' @format A data frame with 370 rows and the following variables:
#' \describe{
#'   \item{ENE}{Indicator of extranodal extension.}
#'   \item{Size}{Size of the largest deposit in millimetres.}
#'   \item{Number}{Number of involved nodes.}
#'   \item{logNumber}{Log-transformed number of involved nodes.}
#'   \item{mortality5yr}{Indicator of 5-year all-cause mortality.}
#'   \item{FU}{Follow-up time in years.}
#'   \item{OS}{Overall survival event indicator.}
#'   \item{DSS}{Disease-specific survival event indicator.}
#' }
#'
#' @references
#' Heller, G. Z. (2024).
#' Simple or complex statistical models: Non-traditional regression models
#' with intuitive interpretations.
#' \emph{Statistical Modelling}, 24(6), 503--519.
#'
"HNcSCC"
