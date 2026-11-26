#' Automatic Parametric Survival Model Fitting
#'
#' Fits parametric survival models for right-censored data using
#' \code{gamlss2}. Separate predictor specifications can be supplied for
#' \code{mu} and \code{sigma}, and the response distribution can either be
#' specified directly or selected automatically using AIC or BIC.
#'
#' @param time A two-sided formula with the time variable on the left and
#'   covariates for the location parameter (mu) on the right. Supports an
#'   optional pipe separator for sigma covariates
#'   (e.g. \code{time ~ age + sex | sex}). Use \code{~ 1} for an
#'   intercept-only model.
#' @param event A numeric or logical vector of event indicators
#'   (1/\code{TRUE} = event occurred, 0/\code{FALSE} = censored).
#'   Can be passed as a vector (e.g. \code{data$status}) or as a column name
#'    evaluated within \code{data} (e.g. \code{status}).
#' @param data A data frame containing all variables referenced in
#'   \code{formula} and \code{sigma.formula}.
#' @param sigma.formula A one-sided formula for the scale parameter sigma.
#'   Defaults to \code{~ 1}.
#' @param family Either \code{NULL} to automatically test all available
#'   survival families (default), a single family string to skip selection
#'   (e.g. \code{"WEI3"}), a character vector to test a subset
#'   (e.g. \code{c("WEI3", "LOGNO2")}), or a named list as returned by
#'   \code{available_survival_families()}. See \code{available_survival_families()}
#'   for all supported families.
#' @param ic Information criterion for distribution selection:
#'   \code{"AIC"} (default) or \code{"BIC"}.
#' @param verbose Logical; if \code{TRUE}, progress information and model
#'   output are printed.
#' @param ... Additional arguments passed to \code{\link[gamlss2]{gamlss2}}.
#' Applied only to the final model fit, not during distribution selection.
#'
#' @section Distribution selection:
#' If multiple candidate families are supplied, \code{autoSurv()} compares
#' them using the full model specification provided in \code{formula} and
#' selects the family with the lowest AIC or BIC.
#'
#' For family selection based on a different model specification, for example
#' an intercept-only model, use \code{find_best_family()} directly and pass the
#' selected family to \code{autoSurv()} via the \code{family} argument.
#'
#' The AIC/BIC values for all tested families are stored in \code{fit$ic_table}
#' as a named numeric vector sorted in ascending order.
#'
#' @return An object of class \code{"autoSurv"}. Use \code{coef()},
#'   \code{summary()}, and \code{plot()} for results.
#'
#'
#' @examples
#' \dontrun{
#' fit <- autoSurv(time ~ age, event = status - 1, data = lung)
#'
#' # View IC table for all tested families
#' fit$ic_table
#' }
#'
#' @examples
#' \dontrun{
#' library(survival)
#'
#' # Automatic distribution selection, intercept-only
#' fit1 <- autoSurv(time ~ 1, event = status - 1, data = lung)
#'
#' summary(fit1)
#' plot(fit1)
#'
#' # With covariates on mu
#' fit2 <- autoSurv(time ~ age + sex, event = status - 1, data = lung)
#'
#' coef(fit2)
#'
#' # With covariates on both mu and sigma
#' fit3 <- autoSurv(time ~ age + sex, sigma.formula = ~ sex,
#'                  event = status - 1, data = lung)
#'
#' # Fix a single family, skip selection
#' fit4 <- autoSurv(time ~ age, event = status - 1,
#'                  data = lung, family = "WEI3")
#'
#'  coef(fit4, print = T)
#'
#' # Restrict search to a subset of families
#' fit5 <- autoSurv(time ~ 1, event = status - 1,
#'                  data = lung, family = c("WEI3", "LOGNO2", "GA"))
#'
#' coef(fit5, print = T, export = T)
#'
#' }
#'
#' @importFrom gamlss gamlss GAIC
#' @importFrom gamlss.cens cens
#' @importFrom survival Surv
#' @importFrom stats as.formula family plogis pnorm update
#' @importFrom utils capture.output
#' @export
autoSurv <- function(time = time ~ 1 | 1,
                     sigma.formula = ~ 1,
                     event,
                     data,
                     family      = NULL,
                     ic            = c("AIC", "BIC"),
                     verbose       = FALSE,
                     ...) {

  ic <- match.arg(ic)

  if (!inherits(time, "formula") || length(time) != 3)
    stop("'time' must be a two-sided formula, e.g. time ~ 1 or time ~ 1 | 1.")

  if (!is.data.frame(data))
    stop("'data' must be a data.frame.")

  lhs           <- deparse(time[[2]])            # "time"
  rhs_full      <- time[[3]]                     #  ~ covariables

  if (inherits(rhs_full, "call") && rhs_full[[1]] == as.name("|")) {
    mu.formula    <- as.formula(paste("~", deparse(rhs_full[[2]])))
    sigma.formula <- as.formula(paste("~", deparse(rhs_full[[3]])))
  } else {
    mu.formula    <- as.formula(paste("~", deparse(rhs_full)))
    # sigma.formula stays as passed by the user (default ~ 1)
  }

  vars_mu    <- all.vars(mu.formula)
  vars_sigma <- all.vars(sigma.formula)
  missing_vars <- setdiff(c(vars_mu, vars_sigma), names(data))
  if (length(missing_vars) > 0) stop(sprintf(
    "Variable(s) not found in 'data': %s",
    paste(missing_vars, collapse = ", ")
  ))


  rhs_mu    <- deparse(mu.formula[[2]])
  rhs_sigma <- deparse(sigma.formula[[2]])
  y <- data[[lhs]]

  event_vec <- eval(substitute(event), envir = data, enclos = parent.frame())
  event <- event_vec

  if (!is.numeric(y))
    stop(sprintf("Time variable '%s' must be numeric.", lhs))
  if (any(y <= 0, na.rm = TRUE))
    stop(sprintf("Time variable '%s' must be strictly positive (> 0).", lhs))
  if (anyNA(y))
    stop(sprintf("Time variable '%s' contains missing values (NA).", lhs))
  if (anyNA(event))
    stop("'event' contains missing values (NA).")
  if (is.logical(event)) {
    event <- as.integer(event)   # TRUE → 1, FALSE → 0
  } else if (is.numeric(event) || is.integer(event)) {
    if (!all(event %in% c(0, 1)))
      stop("'event' must only contain 0 (censored) and 1 (event).")
  } else {
    stop("'event' must be a numeric, integer, or logical vector (0/1 or TRUE/FALSE).")
  }

  if (verbose) message("=== autoSurv: Automatic Parametric Survival Modelling ===\n")

  # Detect censoring
  if (sum(event == 1) == 0)
    stop("No events observed (all observations are censored).")

  pct_censored <- mean(event == 0) * 100
  if (verbose) {
    message(sprintf(
      "Step 1: Censoring detected - %.1f%% censored, %.1f%% events.",
      pct_censored, 100 - pct_censored
    ))
  }
  if (pct_censored > 80) {
    warning(sprintf(
      "%.1f%% of observations are censored. Interpret results with caution.",
      pct_censored
    ))
  }

  if (pct_censored == 0)
    stop("No censoring detected (all observations are events). ")

  # Families
  if (!is.null(family)) {
    if (is.character(family)) {
      all_fams <- available_survival_families()

      family_codes <- unlist(all_fams)
      family_names <- names(all_fams)

      unknown <- setdiff(family, c(family_codes, family_names))

      if (length(unknown) > 0) {
        stop(sprintf(
          "Unknown family/families: %s\nAvailable: %s",
          paste(unknown, collapse = ", "),
          paste(
            sprintf("%s (%s)", family_names, family_codes),
            collapse = ", "
          )
        ))
      }

      # Convert readable names to public family codes
      family <- ifelse(
        family %in% family_names,
        family_codes[match(family, family_names)],
        family
      )

      families_list <- all_fams[family_codes %in% family]

    } else if (is.list(family)) {
      families_list <- family

    } else {
      stop("'family' must be NULL, a character vector, or a named list.")
    }

  } else {
    families_list <- NULL
  }

  single_family <- !is.null(families_list) && length(families_list) == 1L

  ic_table <- NULL
  ic_table_attr <- NULL
  best_ic <- NA_real_

  if (single_family) {

    # Family given directly, fit immediately, no selection step
    best_string <- unlist(
      families_list,
      use.names = FALSE
    )

    best_name <- names(families_list)

    if (verbose) {
      message(sprintf(
        "\nStep 2: Using specified family: %s (%s).",
        best_name,
        best_string
      ))
    }

  } else {

    # Auto-select via find_best_family() using the FULL formula
    # (mu + sigma covariates)

    if (verbose) {
      message(sprintf(
        "\n%s",
        if (is.null(families_list)) {
          "Step 2: No family specified - testing all available survival families."
        } else {
          paste0(
            "Step 2: Testing specified family: ",
            paste(unlist(families_list), collapse = ", "),
            "."
          )
        }
      ))
    }

    if (verbose) {
      message("Step 3: Finding best distribution")
    }

    full_selection_formula <- stats::as.formula(
      paste0(
        lhs,
        " ~ ",
        rhs_mu,
        " | ",
        rhs_sigma
      )
    )

    ic_sorted <- find_best_family(
      time = full_selection_formula,
      event = event,
      data = data,
      family = families_list,
      ic = ic,
      verbose = verbose
    )

    best_string <- names(ic_sorted)[1L]

    best_name <- names(available_survival_families())[
      match(
        best_string,
        unlist(available_survival_families())
      )
    ]

    best_ic <- unname(ic_sorted[1L])

    ic_table_attr <- attr(
      ic_sorted,
      ".gamlss2_models"
    )

    ic_table <- as.numeric(ic_sorted)
    names(ic_table) <- names(ic_sorted)

    if (verbose) {
      message(sprintf(
        "\nStep 4: Best distribution selected: %s (%s = %.4f).",
        best_name,
        ic,
        best_ic
      ))
    }
  }

  best_string_internal <- .normalize_family_code(best_string)

  # Fit model
  intercept_only <- identical(mu.formula, ~1) && identical(sigma.formula, ~1)
  use_cached     <- !single_family && intercept_only &&
    !is.null(ic_table_attr[[best_string]])

  step_label <- if (single_family) "Step 3" else "Step 5"

  if (use_cached) {
    if (verbose) message(sprintf(
      "\n%s: Reusing intercept-only model for %s.", step_label, best_name
    ))
    best_model <- ic_table_attr[[best_string]]

  } else {
    if (verbose) message(sprintf(
      "\n%s: Fitting %s with formula: %s ~ %s | %s.",
      step_label, best_name, lhs, rhs_mu, rhs_sigma
    ))

    data$.time  <- data[[lhs]]
    data$.event <- event

    full_formula <- as.formula(
      paste0("survival::Surv(", lhs, ", .event) ~ ", rhs_mu, " | ", rhs_sigma)
    )

    cens_fam <- .make_censored_family(best_string_internal)

    best_model <- tryCatch({
      invisible(utils::capture.output(
        m <- gamlss2::gamlss2(
          formula = full_formula,
          data    = data,
          family  = cens_fam,
          ...
        ),
        type = "output"
      ))
      m
    }, error = function(e) {
      warning(sprintf("Model fit for '%s' failed: %s", best_string, e$message))
      NULL
    })
  }

  best_model <- .add_quantile_function(
    best_model,
    best_string_internal
  )


  if (verbose) {
    if (single_family) {
      message(sprintf(
        "\n=== Fitted distribution: %s ===\n%s",
        best_name,
        "Use summary(), plot(), predict() for further analysis."
      ))
    } else {
      message(sprintf(
        "\n=== Best distribution: %s (%s = %.4f) ===\n%s",
        best_name, ic, best_ic,
        "Use summary(), plot(), predict() for further analysis."
      ))
    }
  }

  result <- structure(
    list(
      best_model   = best_model,
      best_family  = best_string,
      best_name    = best_name,
      best_ic      = best_ic,
      ic_table     = ic_table,
      ic           = ic,
      n            = nrow(data),
      vcov         = stats::vcov(best_model, method = "numeric"),
      pct_censored = pct_censored,
      mu_formula    = rhs_mu,
      sigma_formula = rhs_sigma,
      data         = data,
      call         = match.call()
    ),
    class = "autoSurv"
  )

  if (verbose) {
    print(result)
  }

  return(invisible(result))
}
