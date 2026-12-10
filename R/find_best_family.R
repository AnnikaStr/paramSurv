#' Find the Best Survival Distribution
#'
#' Fits a set of parametric survival distributions using the supplied model
#' specification and compares them using an information criterion
#' (AIC by default).
#'
#' @param time A two-sided formula with the time variable on the left and
#'   covariates for mu on the right. Use \code{~ 1} for an intercept-only
#'   comparison. Supports a pipe separator for sigma covariates
#'   (e.g. \code{time ~ arm | arm}).
#' @param sigma.formula Optional formula specifying covariate effects on the
#'   scale parameter. Ignored if a sigma model is supplied via the pipe syntax
#'   in \code{time}.
#' @param event A numeric or logical event indicator
#'   (1/\code{TRUE} = event, 0/\code{FALSE} = censored). Can be passed
#'   directly (e.g. \code{data$status}) or evaluated within \code{data}
#'   (e.g. \code{status}).
#' @param data A data frame containing all variables in \code{time}.
#' @param family Either \code{NULL} to test all available families (default),
#'   a character vector (e.g. \code{c("WEI3", "LOGNO2")}), or a named list
#'   from \code{available_survival_families()}.
#' @param ic Information criterion: \code{"AIC"} (default) or \code{"BIC"}.
#' @param verbose Logical; if \code{TRUE}, progress information is printed.
#' @param ... Additional arguments passed to \code{\link[gamlss2]{gamlss2}}.
#'
#' @return A named numeric vector of IC values sorted ascending (best first).
#'   Fitted models are stored as attribute \code{".gamlss2_models"} for
#'   internal use by \code{paramSurv()}.
#'
#' @seealso \code{\link{paramSurv}}, \code{\link{available_survival_families}}
#'
#' @examples
#' \dontrun{
#' library(survival)
#'
#' # Intercept-only comparison
#' find_best_family(time ~ 1, event = status - 1, data = lung)
#'
#' # Restrict to a subset of families
#' find_best_family(
#'   time ~ 1,
#'   event = status - 1,
#'   data = lung,
#'   family = c("WEI3", "LOGNO2", "GA")
#' )
#'
#' # Use BIC instead of AIC
#' find_best_family(
#'   time ~ 1,
#'   event = status - 1,
#'   data = lung,
#'   ic = "BIC"
#' )
#'
#' # See all available families
#' available_survival_families()
#' }
#'
#' @importFrom gamlss2 gamlss2 available_families
#' @importFrom gamlss.cens cens
#' @importFrom survival Surv
#' @export
find_best_family <- function(
    time = time ~ 1 | 1,
    sigma.formula = ~ 1,
    event,
    data = NULL,
    family = NULL,
    ic = c("AIC", "BIC"),
    verbose = FALSE,
    ...
) {

  if (!requireNamespace("gamlss2", quietly = TRUE)) {
    stop(
      "Package 'gamlss2' is required. Please install it with: ",
      "install.packages('gamlss2')"
    )
  }

  mc <- match.call()

  event <- eval(
    mc$event,
    envir = list2env(as.list(data), parent = parent.frame()),
    enclos = parent.frame()
  )

  ic <- match.arg(ic)

  if (!is.null(time) && is.null(data)) {
    stop("'data' must be provided when using 'time'.")
  }

  if (!inherits(time, "formula") || length(time) != 3) {
    stop("'time' must be a two-sided formula, e.g. time ~ 1 | 1.")
  }

  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.")
  }

  lhs <- deparse(time[[2]])

  if (!lhs %in% names(data)) {
    stop(sprintf("Variable '%s' not found in 'data'.", lhs))
  }

  y <- data[[lhs]]

  if (!is.numeric(y)) {
    stop(sprintf("Time variable '%s' must be numeric.", lhs))
  }

  if (any(y <= 0, na.rm = TRUE)) {
    stop(sprintf(
      "Time variable '%s' must be strictly positive (> 0).",
      lhs
    ))
  }

  if (anyNA(y)) {
    stop(sprintf(
      "Time variable '%s' contains missing values (NA).",
      lhs
    ))
  }

  if (is.logical(event)) {
    event <- as.integer(event)

  } else if (is.numeric(event) || is.integer(event)) {

    if (!all(event %in% c(0, 1))) {
      stop("'event' must only contain 0 (censored) and 1 (event).")
    }

  } else {
    stop(
      "'event' must be a numeric, integer, or logical vector ",
      "(0/1 or TRUE/FALSE)."
    )
  }

  if (length(event) != nrow(data)) {
    stop(sprintf(
      "'event' has length %d but 'data' has %d rows.",
      length(event),
      nrow(data)
    ))
  }

  if (anyNA(event)) {
    stop("'event' contains missing values (NA).")
  }

  if (sum(event == 1) == 0) {
    stop("No events observed (all observations are censored).")
  }

  rhs_full <- time[[3]]

  if (inherits(rhs_full, "call") && rhs_full[[1]] == as.name("|")) {

    mu.formula <- stats::as.formula(
      paste("~", deparse(rhs_full[[2]]))
    )

    sigma.formula <- stats::as.formula(
      paste("~", deparse(rhs_full[[3]]))
    )

  } else {

    mu.formula <- stats::as.formula(
      paste("~", deparse(rhs_full))
    )
  }

  vars_mu <- all.vars(mu.formula)
  vars_sigma <- all.vars(sigma.formula)

  missing_vars <- setdiff(
    c(vars_mu, vars_sigma),
    names(data)
  )

  if (length(missing_vars) > 0) {
    stop(sprintf(
      "Variable(s) not found in 'data': %s",
      paste(missing_vars, collapse = ", ")
    ))
  }

  rhs_mu <- deparse(mu.formula[[2]])
  rhs_sigma <- deparse(sigma.formula[[2]])

  data$.time <- y
  data$.event <- event

  model_formula <- stats::as.formula(
    paste0(
      "survival::Surv(",
      lhs,
      ", .event) ~ ",
      rhs_mu,
      " | ",
      rhs_sigma
    )
  )

  n <- nrow(data)

  # Families
  families <- if (is.null(family)) {

    if (verbose) {
      message(
        "No family specified - testing all available survival families."
      )
    }

    available_survival_families()

  } else if (is.character(family)) {

    all_fams <- available_survival_families()

    family_codes <- unlist(all_fams)
    family_names <- names(all_fams)

    unknown <- setdiff(
      family,
      c(family_codes, family_names)
    )

    if (length(unknown) > 0L) {
      stop(sprintf(
        "Unknown family/families: %s\nAvailable: %s",
        paste(unknown, collapse = ", "),
        paste(sprintf("%s (%s)", family_names, family_codes), collapse = ", ")
      ))
    }

    family <- ifelse(
      family %in% family_names,
      family_codes[match(family, family_names)],
      family
    )
    families <- all_fams[match(family, family_codes)]

  } else if (is.list(family)) {

    family

  } else {

    stop(
      "'family' must be NULL, a character vector, or a named list."
    )
  }

  fam_strings <- unlist(
    families,
    use.names = FALSE
  )

  fam_names <- names(families)

  fitted_models <- list()
  ic_vals <- numeric(0)

  for (i in seq_along(fam_strings)) {

    fs <- fam_strings[i]                  # public code, e.g. "LOGLO"
    fs_internal <- .normalize_family_code(fs)  # internal code, e.g. "LO"
    fname <- fam_names[i]

    if (verbose) {
      message(
        sprintf(
          "  Fitting %s (%s)...",
          fname,
          fs
        )
      )
    }

    fam_obj <- .make_censored_family(fs_internal)

    if (is.null(fam_obj)) {
      next
    }

    # Fit with gamlss2
    mod <- tryCatch({

      suppressWarnings(
        utils::capture.output(
          {
            m <- gamlss2::gamlss2(
              formula = model_formula,
              data = data,
              family = fam_obj,
              ...
            )
          },
          type = "output"
        )
      )

      m

    }, error = function(e) {

      if (verbose) {
        message(sprintf(
          "  Skipping %s (%s): %s",
          fname,
          fs,
          conditionMessage(e)
        ))
      }

      NULL
    })

    if (is.null(mod)) {
      next
    }

    ic_val <- tryCatch(
      gamlss2::GAIC(
        mod,
        k = if (ic == "BIC") log(n) else 2
      ),
      error = function(e) NA_real_
    )

    fitted_models[[fs]] <- mod
    ic_vals[fs] <- ic_val
  }

  ic_vals <- ic_vals[!is.na(ic_vals)]

  if (length(ic_vals) == 0L) {
    stop(
      "All family fits failed. Check your data or the chosen families."
    )
  }

  ic_sorted <- sort(ic_vals)

  # Store additional information

  attr(ic_sorted, ".gamlss2_models") <- fitted_models
  attr(ic_sorted, "ic") <- ic
  attr(ic_sorted, "family_names") <- fam_names
  attr(ic_sorted, "family_strings") <- fam_strings

  class(ic_sorted) <- c(
    "paramSurv_ic_table",
    class(ic_sorted)
  )

  if (verbose) {
    print(ic_sorted)
  }

  return(invisible(ic_sorted))
}

