#' Illustrative two-arm clinical trial dataset
#'
#' A reconstructed individual patient dataset from a two-arm clinical trial,
#' included as an illustrative example. The dataset contains 363 observations
#' from two treatment groups. For simplicity, the original treatment labels
#' have been replaced by "Treatment A" and "Treatment B".
#'
#' @format A data frame with 363 rows and 3 variables:
#' \describe{
#'   \item{Time}{Observed follow-up time.}
#'   \item{Event}{Event indicator (1 = event, 0 = right-censored).}
#'   \item{Treatment}{Treatment group ("Treatment A" or "Treatment B").}
#' }
#'
"trial_example"
