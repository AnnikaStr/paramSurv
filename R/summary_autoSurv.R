# ------------------------------------------------------------------------------
#' Print an autoSurv Model
#'
#' Displays a compact summary of a fitted \code{autoSurv} model, including
#' the selected family, link functions, fit statistics, and next steps.
#'
#' @param x An object of class \code{"autoSurv"}.
#' @param ... Additional arguments.
#'
#' @return Invisibly returns \code{x}.
#'
#' @examples
#' \dontrun{
#' fit <- autoSurv(time ~ age, event = status - 1, data = lung)
#' print(fit)   # or simply: fit
#' }
#'
#' @export
print.autoSurv <- function(x, ...) {
  m        <- x$best_model
  ic_label <- if (!is.null(x$ic)) x$ic else "AIC"
  width    <- 54L
  rule     <- strrep("\u2500", width)

  n_obs   <- tryCatch(as.integer(m$nobs)[1],     error = function(e) NA_integer_)
  if (is.null(n_obs) || is.na(n_obs)) n_obs <- x$n
  ll_val  <- tryCatch(as.numeric(m$logLik)[1],   error = function(e) NA_real_)
  df_val  <- tryCatch(as.numeric(m$df)[1],        error = function(e) NA_real_)
  dev_val <- tryCatch(as.numeric(m$deviance)[1],  error = function(e) NA_real_)
  aic_val <- if (!is.na(dev_val) && !is.na(df_val)) dev_val + 2 * df_val else NA_real_
  bic_val <- if (!is.na(dev_val) && !is.na(df_val) && !is.na(n_obs))
    dev_val + log(n_obs) * df_val else NA_real_

  fmt <- function(v, digits = 4)
    if (!is.null(v) && length(v) > 0 && !is.na(v)) sprintf("%.*f", digits, v) else "  -"

  selection_info <- if (!is.null(x$ic_table)) {
    sprintf("Auto-selected from %d families (%s)", length(x$ic_table), ic_label)
  } else {
    "Specified directly"
  }

  links <- tryCatch({
    lnk <- m$family$links
    if (!is.null(lnk) && !is.null(names(lnk)))
      paste(names(lnk), lnk, sep = " = ", collapse = ", ")
    else NULL
  }, error = function(e) NULL)

  mu_formula    <- if (!is.null(x$mu_formula))    x$mu_formula    else "1"
  sigma_formula <- if (!is.null(x$sigma_formula)) x$sigma_formula else "1"

  cat("\n")
  cat(rule, "\n", sep = "")
  cat("  easySurv \u2022 Parametric Survival Model\n")
  cat(rule, "\n", sep = "")
  cat(sprintf("  Family        : %s\n", x$best_name))
  if (!is.null(x$ic_table))
    cat(sprintf("  Selection     : %s\n", selection_info))
  if (!is.null(links))
    cat(sprintf("  Link function : %s\n", links))
  cat(sprintf("  mu            : ~ %s\n", mu_formula))
  cat(sprintf("  sigma         : ~ %s\n", sigma_formula))
  cat(rule, "\n", sep = "")
  if (!is.na(n_obs))
    cat(sprintf("  n             : %d  (%.1f%% censored)\n", n_obs, x$pct_censored))
  if (!is.na(df_val))
    cat(sprintf("  df            : %g\n",        df_val))
  if (!is.na(ll_val))
    cat(sprintf("  Log-Lik       : %s\n",        fmt(ll_val)))
  if (!is.na(dev_val))
    cat(sprintf("  Deviance      : %s\n",        fmt(dev_val)))
  if (!is.na(aic_val))
    cat(sprintf("  AIC           : %s\n",        fmt(aic_val)))
  if (!is.na(bic_val))
    cat(sprintf("  BIC           : %s\n",        fmt(bic_val)))

  cat(rule, "\n", sep = "")
  cat("  Next steps:\n")
  cat("    summary(fit)   coefficients & model details\n")
  cat("    plot(fit)      effect & diagnostic plots\n")
  cat("    predict(fit)   predict for new data\n")
  cat(rule, "\n\n", sep = "")

  invisible(x)
}




# ------------------------------------------------------------------------------
#' Summarise an autoSurv Model
#'
#' Prints a detailed summary of a fitted \code{autoSurv} model, including
#' fit statistics and coefficient tables for all distributional parameters.
#'
#' @param object An object of class \code{"autoSurv"}.
#' @param ... Additional arguments.
#'
#' @return Invisibly returns \code{object}.
#'
#' @examples
#' \dontrun{
#' fit <- autoSurv(time ~ age, event = status - 1, data = lung)
#' summary(fit)
#' }
#'
#' @export
summary.autoSurv <- function(object, ...) {
  m     <- object$best_model
  width <- 54L
  rule  <- strrep("\u2500", width)

  fmt <- function(v, digits = 4)
    if (!is.null(v) && length(v) > 0 && !is.na(v)) sprintf("%.*f", digits, v) else "  -"

  fmt_p <- function(x)
    ifelse(is.na(x), "  -",
           ifelse(x < 0.001, "<0.001",
                  formatC(x, digits = 3, format = "f")))

  stars <- function(p)
    ifelse(is.na(p), "",
           ifelse(p < 0.001, "***",
                  ifelse(p < 0.01,  "**",
                         ifelse(p < 0.05,  "*",
                                ifelse(p < 0.1,   ".", "")))))

  # --- Fit statistics
  n_obs   <- tryCatch(as.integer(m$nobs)[1],     error = function(e) NA_integer_)
  ll_val  <- tryCatch(as.numeric(m$logLik)[1],   error = function(e) NA_real_)
  df_val  <- tryCatch(as.numeric(m$df)[1],       error = function(e) NA_real_)
  dev_val <- tryCatch(as.numeric(m$deviance)[1], error = function(e) NA_real_)
  aic_val <- if (!is.na(dev_val) && !is.na(df_val)) dev_val + 2 * df_val else NA_real_
  bic_val <- if (!is.na(dev_val) && !is.na(df_val) && !is.na(n_obs))
    dev_val + log(n_obs) * df_val else NA_real_

  links <- tryCatch({
    lnk <- m$family$links
    if (!is.null(lnk) && !is.null(names(lnk)))
      paste(names(lnk), lnk, sep = " = ", collapse = ", ")
    else NULL
  }, error = function(e) NULL)

  # --- Parse coefficients from summary output
  lines <- capture.output(summary(m))

  parse_coef_block <- function(par_prefix) {
    # gamlss2 prefixes rows with e.g. "mu.", "sigma."
    coef_lines <- grep(
      sprintf("^\\s*%s\\.", par_prefix),
      lines, value = TRUE
    )
    if (length(coef_lines) == 0) return(NULL)
    do.call(rbind, lapply(coef_lines, function(l) {
      parts <- strsplit(trimws(l), "\\s+")[[1]]
      parts <- parts[!grepl("^[*.]+$", parts)]
      term  <- sub(sprintf("^%s\\.", par_prefix), "", parts[1])
      if (grepl("^(s|pb|ps|cs|lo|re|random)\\s*\\(", term)) {
        return(NULL)
      }
      pval  <- suppressWarnings(as.numeric(parts[5]))
      if (is.na(pval) && length(parts) >= 5 && grepl("<", parts[5])) pval <- 0
      data.frame(
        Term     = term,
        Estimate = as.numeric(parts[2]),
        SE       = as.numeric(parts[3]),
        t        = as.numeric(parts[4]),
        p        = pval,
        stringsAsFactors = FALSE
      )
    }))
  }

  parse_smooth_terms <- function() {
    smooth_start <- grep("^Smooth terms:", lines)

    if (length(smooth_start) == 0L) {
      return(NULL)
    }

    smooth_lines <- lines[(smooth_start + 1L):length(lines)]

    # stop at next separator
    stop_idx <- grep("^\\*[-]+", smooth_lines)

    if (length(stop_idx) > 0L) {
      smooth_lines <- smooth_lines[seq_len(stop_idx[1L] - 1L)]
    }

    smooth_lines <- trimws(smooth_lines)
    smooth_lines <- smooth_lines[nzchar(smooth_lines)]

    if (length(smooth_lines) < 2L) {
      return(NULL)
    }

    terms <- strsplit(smooth_lines[1L], "\\s+")[[1]]
    edf   <- strsplit(smooth_lines[2L], "\\s+")[[1]]

    if (edf[1L] == "edf") {
      edf <- edf[-1L]
    }

    data.frame(
      Term = terms,
      EDF = as.numeric(edf),
      stringsAsFactors = FALSE
    )
  }
  co      <- m$coefficients
  params  <- names(co)  # e.g. c("mu", "sigma")

  # --- Print header ---
  cat("\n", rule, "\n", sep = "")
  cat("  easySurv \u2022 Summary\n")
  cat(rule, "\n", sep = "")
  cat(sprintf("  Family        : %s\n", object$best_name))
  if (!is.null(links))
    cat(sprintf("  Link functions: %s\n", links))
  cat(sprintf("  mu            : ~ %s\n", object$mu_formula    %||% "1"))
  cat(sprintf("  sigma         : ~ %s\n", object$sigma_formula %||% "1"))
  if (!is.na(n_obs))
    cat(sprintf("  n             : %d  (%.1f%% censored)\n", n_obs, object$pct_censored))
  if (!is.na(df_val))  cat(sprintf("  df            : %g\n",  df_val))
  if (!is.na(ll_val))  cat(sprintf("  Log-Lik       : %s\n",  fmt(ll_val)))
  if (!is.na(dev_val)) cat(sprintf("  Deviance      : %s\n",  fmt(dev_val)))
  if (!is.na(aic_val)) cat(sprintf("  AIC           : %s\n",  fmt(aic_val)))
  if (!is.na(bic_val)) cat(sprintf("  BIC           : %s\n",  fmt(bic_val)))
  cat(rule, "\n", sep = "")

  for (par in params) {
    d <- parse_coef_block(par)
    if (is.null(d)) next

    cat(sprintf("\n  %s parameter\n", tools::toTitleCase(par)))
    cat("  ", strrep("\u2500", 72), "\n", sep = "")
    cat(sprintf(
      "  %-20s %10s %10s %7s %9s\n",
      "Term", "Estimate", "Std.Error", "t", "Pr(>|t|)"
    ))
    cat("  ", strrep("\u2500", 72), "\n", sep = "")

    for (i in seq_len(nrow(d))) {
      r <- d[i, ]
      cat(sprintf(
        "  %-20s %10.4f %10.4f %7.3f  %s %s\n",
        r$Term, r$Estimate, r$SE, r$t,
        fmt_p(r$p), stars(r$p)
      ))
    }
  }

  cat("\n")
  cat("  Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1\n")

  smooths <- parse_smooth_terms()

  if (!is.null(smooths)) {

    smooths$Parameter <- sub("\\..*$", "", smooths$Term)
    smooths$Term <- sub("^[^.]+\\.", "", smooths$Term)

    cat("\n  Smooth terms\n")
    cat("  ", strrep("\u2500", 72), "\n", sep = "")
    cat(sprintf(
      "  %-10s %-24s %8s\n",
      "Parameter", "Term", "edf"
    ))
    cat("  ", strrep("\u2500", 72), "\n", sep = "")

    for (i in seq_len(nrow(smooths))) {
      cat(sprintf(
        "  %-10s %-24s %8.4f\n",
        smooths$Parameter[i],
        smooths$Term[i],
        smooths$EDF[i]
      ))
    }
  }

  cat("  ", strrep("\u2500", 72), "\n", sep = "")

  invisible(object)
}



# ------------------------------------------------------------------------------
#' Coefficients of an autoSurv Model
#'
#' Extracts and displays parameter estimates for a fitted \code{autoSurv} model.
#'
#' @param object An object of class \code{"autoSurv"}.
#' @param what Character string specifying which parameter to extract
#'   (e.g. \code{"mu"} or \code{"sigma"}). If \code{NULL} (default),
#'   all parameters are returned.
#' @param print Logical. If \code{TRUE}, displays a formatted table in the
#'   RStudio Viewer. Default is \code{FALSE}.
#' @param export Logical. If \code{TRUE}, saves the table as a
#'   \code{.docx} file in the working directory. Default is \code{FALSE}.
#' @param ... Additional arguments.
#'
#' @return A data frame with columns \code{Component}, \code{Term},
#'   \code{Estimate}, \code{SE}, \code{z}, and \code{p}, returned invisibly.
#'
#' @examples
#' \dontrun{
#' fit <- autoSurv(time ~ age, event = status - 1, data = lung)
#'
#' coef(fit)                          # console output
#' coef(fit, print = TRUE)            # Viewer table
#' coef(fit, export = TRUE)           # save as Word
#' coef(fit, what = "mu")             # only mu parameter
#' }
#'
#' @export
coef.autoSurv <- function(object,
                          what = NULL,
                          print = FALSE,
                          export = FALSE,
                          ...) {

  m <- object$best_model

  # -------------------------------------------------------------------------
  # Extract coefficients and covariance matrix directly
  est <- stats::coef(m)

  V <- if (!is.null(object$vcov)) {
    object$vcov
  } else {
    stats::vcov(m)
  }

  if (is.null(names(est))) {
    stop("Model coefficients do not have names.", call. = FALSE)
  }

  if (is.null(rownames(V))) {
    stop(
      "The variance-covariance matrix does not have row names.",
      call. = FALSE
    )
  }

  missing_coef <- setdiff(names(est), rownames(V))

  if (length(missing_coef) > 0L) {
    stop(
      "The following coefficients are missing from the ",
      "variance-covariance matrix: ",
      paste(missing_coef, collapse = ", "),
      call. = FALSE
    )
  }

  # Ensure identical order
  V <- V[names(est), names(est), drop = FALSE]

  se   <- sqrt(diag(V))
  zval <- est / se
  pval <- 2 * stats::pnorm(abs(zval), lower.tail = FALSE)

  # Names are expected to look like:
  # mu.p.(Intercept)
  # mu.p.logNumber
  # sigma.p.(Intercept)

  has_parameter_prefix <- grepl("\\.p\\.", names(est))

  if (!all(has_parameter_prefix)) {
    stop(
      "Unexpected coefficient names: ",
      paste(names(est)[!has_parameter_prefix], collapse = ", "),
      call. = FALSE
    )
  }

  component <- sub("\\.p\\..*$", "", names(est))
  term      <- sub("^.*?\\.p\\.", "", names(est))

  df <- data.frame(
    Component = toupper(component),
    Term      = term,
    Estimate  = unname(as.numeric(est)),
    SE        = unname(as.numeric(se)),
    z         = unname(as.numeric(zval)),
    p         = unname(as.numeric(pval)),
    stringsAsFactors = FALSE
  )

  # Extract smooth terms
  smooth_df <- .parse_smooth_terms(m)

  if (!is.null(smooth_df)) {

    smooth_df$Component <- toupper(
      sub("\\..*$", "", smooth_df$Term)
    )

    smooth_df$Term <- sub(
      "^[^.]+\\.",
      "",
      smooth_df$Term
    )
  }

  # Select one distributional parameter
  if (!is.null(what)) {

    what <- tolower(what)
    available <- unique(tolower(df$Component))

    if (!what %in% available) {
      stop(
        sprintf(
          "No coefficients found for '%s'. Available: %s",
          what,
          paste(available, collapse = ", ")
        ),
        call. = FALSE
      )
    }

    df <- df[
      tolower(df$Component) == what,
      ,
      drop = FALSE
    ]

    if (!is.null(smooth_df)) {
      smooth_df <- smooth_df[
        tolower(smooth_df$Component) == what,
        ,
        drop = FALSE
      ]
    }
  }

  # Formatting helpers
  fmt_p <- function(x) {
    ifelse(
      is.na(x),
      "-",
      ifelse(
        x < 0.001,
        "<0.001",
        formatC(x, digits = 3, format = "f")
      )
    )
  }

  significance <- function(x) {
    ifelse(
      is.na(x), "",
      ifelse(
        x < 0.001, "***",
        ifelse(
          x < 0.01, "**",
          ifelse(
            x < 0.05, "*",
            ifelse(x < 0.1, ".", "")
          )
        )
      )
    )
  }



  # Console output
  if (!isTRUE(print) && !isTRUE(export)) {

    for (par in unique(df$Component)) {

      d <- df[df$Component == par, , drop = FALSE]

      cat(sprintf(
        "\n  %s parameter\n",
        tools::toTitleCase(tolower(par))
      ))

      cat("  ", strrep("\u2500", 72), "\n", sep = "")

      cat(sprintf(
        "  %-28s %10s %10s %8s %10s\n",
        "Term",
        "Estimate",
        "Std.Error",
        "z",
        "p-value"
      ))

      cat("  ", strrep("\u2500", 72), "\n", sep = "")

      for (i in seq_len(nrow(d))) {

        r <- d[i, , drop = FALSE]

        cat(sprintf(
          "  %-28s %10.4f %10.4f %8.3f %10s %s\n",
          r$Term,
          r$Estimate,
          r$SE,
          r$z,
          fmt_p(r$p),
          significance(r$p)
        ))
      }
    }

    cat(
      "\n  Signif. codes: ",
      "0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1\n",
      sep = ""
    )

    if (!is.null(smooth_df) && nrow(smooth_df) > 0L) {

      cat("\n  Smooth terms\n")
      cat("  ", strrep("\u2500", 72), "\n", sep = "")

      cat(sprintf(
        "  %-12s %-42s %10s\n",
        "Parameter",
        "Term",
        "edf"
      ))

      cat("  ", strrep("\u2500", 72), "\n", sep = "")

      for (i in seq_len(nrow(smooth_df))) {

        cat(sprintf(
          "  %-12s %-42s %10.4f\n",
          tolower(smooth_df$Component[i]),
          smooth_df$Term[i],
          smooth_df$EDF[i]
        ))
      }

      cat("  ", strrep("\u2500", 72), "\n", sep = "")
    }

    cat("\n")
  }

  # Build formatted gt tables only when needed
  if (isTRUE(print) || isTRUE(export)) {

    if (!requireNamespace("gt", quietly = TRUE)) {
      stop(
        "Package 'gt' is required for formatted output.",
        call. = FALSE
      )
    }

    # Coefficient table
    df_gt <- df

    df_gt$Component <- tools::toTitleCase(
      tolower(df_gt$Component)
    )

    df_gt$Significance <- significance(df_gt$p)

    tbl_coef <- df_gt |>
      gt::gt(
        groupname_col = "Component"
      ) |>
      gt::tab_header(
        title = "Coefficients",
        subtitle = paste(
          "Family:",
          object$best_name
        )
      ) |>
      gt::fmt_number(
        columns = c("Estimate", "SE", "z"),
        decimals = 4
      ) |>
      gt::fmt(
        columns = "p",
        fns = fmt_p
      ) |>
      gt::cols_label(
        .list = list(
          Term         = "Term",
          Estimate     = "Estimate",
          SE           = "Std. Error",
          z            = "z value",
          p            = "p-value",
          Significance = ""
        )
      ) |>
      gt::tab_style(
        style = gt::cell_text(
          weight = "bold",
          color = "#0072B2"
        ),
        locations = gt::cells_body(
          columns = "Significance"
        )
      ) |>
      gt::tab_style(
        style = gt::cell_text(weight = "bold"),
        locations = gt::cells_row_groups()
      ) |>
      gt::tab_source_note(
        source_note = paste0(
          "Signif. codes: 0 '***' 0.001 '**' 0.01 ",
          "'*' 0.05 '.' 0.1 ' ' 1"
        )
      ) |>
      gt::opt_stylize(style = 1)


    # Smooth-term table
    tbl_smooth <- NULL

    if (!is.null(smooth_df) && nrow(smooth_df) > 0L) {

      smooth_gt <- data.frame(
        Parameter = tolower(smooth_df$Component),
        Term      = smooth_df$Term,
        EDF       = smooth_df$EDF,
        stringsAsFactors = FALSE
      )

      tbl_smooth <- smooth_gt |>
        gt::gt() |>
        gt::tab_header(
          title = "Smooth terms"
        ) |>
        gt::fmt_number(
          columns = "EDF",
          decimals = 4
        ) |>
        gt::cols_label(
          .list = list(
            Parameter = "Parameter",
            Term      = "Term",
            EDF       = "edf"
          )
        )|>
        gt::opt_stylize(style = 1)  |>
        gt::tab_options(
          table.width = gt::pct(100),
          container.height = gt::px(120),
          data_row.padding = gt::px(2)
        )
    }


    # Combine tables
    if (!is.null(tbl_smooth)) {
      tbl_out <- gt::gt_group(
        tbl_coef,
        tbl_smooth
      )
    } else {
      tbl_out <- tbl_coef
    }


    # RStudio Viewer
    if (isTRUE(print)) {
      base::print(tbl_out)
    }

    # Word export
    if (isTRUE(export)) {

      timestamp <- format(
        Sys.time(),
        "%Y%m%d_%H%M%S"
      )

      filename <- paste0(
        "coefficients_",
        timestamp,
        ".docx"
      )

      gt::gtsave(
        data = tbl_out,
        filename = filename
      )

      message(
        "Table saved as: ",
        normalizePath(
          filename,
          winslash = "/",
          mustWork = FALSE
        )
      )
    }
  }


  if (isTRUE(print) || isTRUE(export)) {
    return(invisible(tbl_out))
  }

  return(invisible(df))

}


# ------------------------------------------------------------------------------
#' Plot an autoSurv Model
#'
#' Produces effect or residual diagnostic plots for a fitted
#' \code{autoSurv} model using the underlying \code{gamlss2} plot method.
#'
#' @param x An object of class \code{"autoSurv"}.
#' @param parameter Character or integer specifying the distributional
#'   parameter for which the plot should be produced.
#' @param which Type of plot. Available options are \code{"effects"},
#'   \code{"hist-resid"}, \code{"qq-resid"}, and \code{"scatter-resid"}.
#'   The default is \code{"effects"}.
#' @param terms Character or integer specifying the model term to plot.
#' @param scale Logical; if \code{TRUE}, effect plots use a common
#'   y-axis scale.
#' @param spar Logical; if \code{TRUE}, graphical parameters are set
#'   automatically.
#' @param ... Additional graphical arguments passed to the underlying
#'   \code{gamlss2} plot method.
#'
#' @return Called for its side effect (plots). Returns invisibly.
#'
#' @export
plot.autoSurv <- function(x,
                          parameter = NULL,
                          which = "effects",
                          terms = NULL,
                          scale = TRUE,
                          spar = TRUE,
                          ...) {

  graphics::plot(
    x$best_model,
    parameter = parameter,
    which = which,
    terms = terms,
    scale = scale,
    spar = spar,
    ...
  )
}


# ------------------------------------------------------------------------------
#' Predict from an autoSurv Model
#'
#' Obtains predictions from a fitted \code{autoSurv} model using the
#' underlying \code{gamlss2} model.
#'
#' @param object An object of class \code{"autoSurv"}.
#' @param newdata Optional data frame containing new observations for which
#'   predictions should be obtained.
#' @param ... Additional arguments passed to the underlying
#'   \code{gamlss2} prediction method.
#'
#' @return Predicted distributional parameters for the supplied observations.
#'
#' @export
predict.autoSurv <- function(object, newdata = NULL, ...) {
  stats::predict(
    object$best_model,
    newdata = newdata,
    ...
  )
}



# ------------------------------------------------------------------------------
#' Plot Kaplan-Meier curve using ggsurvfit
#'
#' Creates Kaplan-Meier curves for one or more groups using
#' \code{ggsurvfit}, with optional confidence intervals, censoring marks,
#' risk tables, custom colors, and group labels.
#'
#' @param time Formula specifying time and grouping, e.g. \code{time ~ 1 | 1} for
#'   no groups, \code{time ~ group} for grouped curves. The LHS is the time variable,
#'   the RHS the grouping variable (\code{~ 1} for none).
#' @param event Event indicator variable (unquoted or as string)
#' @param data A data frame containing the variables in \code{time} and \code{event}
#' @param title Plot title. Default "Kaplan-Meier Curve"
#' @param xlab X-axis label. Default "Time"
#' @param ylab Y-axis label. Default "Survival probability"
#' @param conf.int Logical, show confidence interval? Default TRUE
#' @param censor.mark Logical, show censor marks? Default TRUE
#' @param risk.table Logical, show risk table? Default TRUE
#' @param risk.table.stat Statistic for risk table. Default "n.risk"
#' @param risk.table.label Label for risk table. Default "Number at risk"
#' @param ylim Numeric vector of length 2. Default c(0, 1)
#' @param colors Optional vector of colors for the survival curves. For grouped
#'   curves, colors can be supplied as a named vector corresponding to the
#'   group levels.
#' @param labels Optional character vector of labels for the groups.
#' @param ... Further ggplot2 layers passed to the plot.
#'
#' @return A ggsurvfit plot object
#'
#' @examples
#' library(survival)
#' data(veteran)
#'
#' # KM curve without grouping
#' plot_km(time ~ 1, event = status, data = veteran)
#'
#' # Grouped by treatment
#' veteran$treatment <- factor(
#'   veteran$trt,
#'   levels = c(1, 2),
#'   labels = c("Standard", "Test")
#' )
#' plot_km(time ~ treatment, event = status, data = veteran)
#'
#' # Custom colors and labels
#' plot_km(
#'   time ~ treatment,
#'   event = status,
#'   data = veteran,
#'   colors = c("Standard" = "steelblue3", "Test" = "firebrick3")
#' )
#'
#' # Without confidence interval and risk table
#' plot_km(
#'   time ~ treatment,
#'   event = status,
#'   data = veteran,
#'   conf.int = FALSE,
#'   risk.table = FALSE,
#'   title = "Survival by Treatment Group",
#'   xlab = "Days",
#'   ylab = "Survival probability"
#' )
#'
#' @export
plot_km <- function(time             = time ~ 1 | 1,
                    event,
                    data,
                    title            = "Kaplan-Meier Curve",
                    xlab             = "Time",
                    ylab             = "Survival probability",
                    conf.int         = TRUE,
                    censor.mark      = TRUE,
                    risk.table       = TRUE,
                    risk.table.stat  = "n.risk",
                    risk.table.label = "Number at risk",
                    ylim             = c(0, 1),
                    colors           = NULL,   # NEU
                    labels           = NULL,   # NEU
                    ...) {

  time_var  <- all.vars(time)[1]
  rhs_vars  <- all.vars(update(time, 0 ~ .))
  group_var <- if (length(rhs_vars) == 0 || rhs_vars == "1") NULL else rhs_vars[1]
  event_var <- deparse(substitute(event))

  surv_lhs <- paste0("survival::Surv(", time_var, ", ", event_var, ")")
  surv_rhs <- if (is.null(group_var)) "1" else group_var
  formula   <- as.formula(paste(surv_lhs, "~", surv_rhs))

  p <- ggsurvfit::survfit2(formula, data = data) |>
    ggsurvfit::ggsurvfit() +
    ggplot2::ylim(ylim) +
    ggplot2::xlab(xlab) +
    ggplot2::ylab(ylab) +
    ggplot2::ggtitle(title) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      axis.text.x     = ggplot2::element_text(size = 12, angle = 0, hjust = 0.5),
      axis.text.y     = ggplot2::element_text(size = 12),
      axis.title.x    = ggplot2::element_text(size = 13),
      axis.title.y    = ggplot2::element_text(size = 13),
      legend.position = "bottom",
      legend.text     = ggplot2::element_text(size = 13),
      legend.title    = ggplot2::element_text(size = 12),
      plot.title      = ggplot2::element_text(size = 13, hjust = 0.5)
    ) +
    list(...)


  if (conf.int)    p <- p + ggsurvfit::add_confidence_interval()
  if (censor.mark) p <- p + ggsurvfit::add_censor_mark()
  if (risk.table)  p <- p + ggsurvfit::add_risktable(
    risktable_stats = risk.table.stat,
    stats_label     = risk.table.label
  )
  if (!is.null(colors) && !is.null(group_var)) {

    fit_tmp <- ggsurvfit::survfit2(formula, data = data)
    internal_names <- names(fit_tmp$strata)

    simple_names <- sub(paste0("^", group_var, "="), "", internal_names)

    if (is.null(names(colors))) {
      names(colors) <- simple_names
    }

    colors_simple <- colors[simple_names]
    names(colors_simple) <- simple_names

    colors_internal <- colors[simple_names]
    names(colors_internal) <- internal_names

    colors_final <- c(colors_simple, colors_internal)

    if (is.null(labels)) {
      labels_final <- simple_names
      names(labels_final) <- simple_names
    } else {
      labels_final <- labels[simple_names]
      names(labels_final) <- simple_names
    }

    p <- p +
      ggplot2::scale_color_manual(
        values = colors_final,
        labels = labels_final,
        name = group_var,
        drop = FALSE
      ) +
      ggplot2::scale_fill_manual(
        values = colors_final,
        labels = labels_final,
        name = group_var,
        drop = FALSE
      )
  }

  # Unstratified plot
  if (is.null(group_var)) {

    single_color <- unname(colors[1])

    for (i in seq_along(p$layers)) {

      geom_name <- class(p$layers[[i]]$geom)[1]

      if (geom_name %in% c("GeomStep", "GeomLine")) {
        p$layers[[i]]$aes_params$colour <- single_color
      }

      if (geom_name %in% c("GeomRibbon", "GeomArea")) {
        p$layers[[i]]$aes_params$fill <- single_color
      }

      if (geom_name %in% c("GeomPoint")) {
        p$layers[[i]]$aes_params$colour <- single_color
      }
    }

    p <- p +
      ggplot2::theme(legend.position = "none")
  }
  p
}




# ------------------------------------------------------------------------------
#' Predicted Median Survival by Categorical Covariate Levels
#'
#' Computes predicted median survival times for categorical covariates
#' from a fitted \code{autoSurv} model.
#'
#' For each level of a categorical covariate, predicted median survival
#' times are obtained by averaging over the observed values of any additional
#' covariates in the model. Uncertainty is quantified by simulation from the
#' asymptotic multivariate normal distribution of the estimated model
#' coefficients, following King, Tomz, and Wittenberg (2000).
#'
#' @param object An object of class \code{"autoSurv"}.
#' @param variables Optional character vector specifying the categorical
#'   variables to evaluate. If \code{NULL}, all factor, character, and logical
#'   variables in the location (\code{mu}) model are used.
#' @param newdata Optional data frame used for prediction. If \code{NULL},
#'   \code{object$data} is used.
#' @param B Integer. Number of simulation draws. Default is 1000.
#' @param conf_level Confidence level for confidence intervals. Default is 0.95.
#' @param seed Optional integer seed for reproducibility.
#' @param print Logical. If \code{TRUE}, prints a formatted table.
#'
#' @return A data frame containing the variable, category, predicted median
#'   survival time (\code{Estimate}), simulation-based standard error
#'   (\code{SE}), and confidence interval (\code{ci_lower},
#'   \code{ci_upper}).
#'
#' @references
#' King, G., Tomz, M., & Wittenberg, J. (2000).
#' Making the Most of Statistical Analyses: Improving Interpretation and
#' Presentation.
#' \emph{American Journal of Political Science}, 44(2), 347--361.
#'
#' @examples
#' \dontrun{
#' surv_data <- function(n = 100, seed = 42) {
#'   set.seed(seed)
#'   data.frame(
#'     time   = rweibull(n, shape = 1.5, scale = 10),
#'     status = rbinom(n, 1, 0.7),
#'     age    = rnorm(n, 60, 10),
#'     group  = factor(sample(c("A", "B"), n, replace = TRUE))
#'   )
#' }
#'
#' AB <- surv_data(1000)
#'
#' mod2 <- autoSurv(
#'   time ~ age + group,
#'   event = status,
#'   data = AB
#' )
#'
#' get_median(
#'   mod2,
#'   variables = "group",
#'   B = 5000,
#'   seed = 123
#' )
#' }
#'
#' @export
get_median <- function(object,
                       variables = NULL,
                       newdata = NULL,
                       B = 1000,
                       conf_level = 0.95,
                       seed = NULL,
                       print = TRUE) {

  if (!requireNamespace("MASS", quietly = TRUE)) {
    stop("Package 'MASS' is required.")
  }

  if (!is.numeric(B) || length(B) != 1L || B < 2) {
    stop("'B' must be an integer greater than 1.")
  }

  if (!is.numeric(conf_level) ||
      length(conf_level) != 1L ||
      conf_level <= 0 ||
      conf_level >= 1) {
    stop("'conf_level' must be between 0 and 1.")
  }

  if (!is.null(seed)) {
    set.seed(seed)
  }

  m         <- object$best_model
  fam       <- object$best_family
  V_hat     <- object$vcov
  data_used <- if (is.null(newdata)) object$data else newdata

  if (is.null(data_used)) {
    stop(
      "No data available. Store the original data in object$data ",
      "or supply it via 'newdata'."
    )
  }

  if (is.null(V_hat) || anyNA(V_hat)) {
    stop(
      "The variance-covariance matrix is missing or contains NA values."
    )
  }

  # Coefficients and covariance matrix
  b_hat <- unlist(stats::coef(m))

  if (length(b_hat) != nrow(V_hat)) {
    stop(
      "The number of coefficients does not match the dimensions of ",
      "the variance-covariance matrix."
    )
  }

  if (!is.null(colnames(V_hat)) &&
      !is.null(names(b_hat)) &&
      all(names(b_hat) %in% colnames(V_hat))) {

    V_hat <- V_hat[
      names(b_hat),
      names(b_hat),
      drop = FALSE
    ]
  }

  # Inverse-link functions
  inv_link <- function(link) {
    switch(
      as.character(link),
      log      = exp,
      identity = identity,
      logit    = plogis,
      probit   = pnorm,
      stop(sprintf("Unsupported link: '%s'.", link))
    )
  }

  inv_mu    <- inv_link(family(m)$links["mu"])
  inv_sigma <- inv_link(family(m)$links["sigma"])


  # Median survival function
  median_fn <- switch(
    fam,

    "LOGNO2" = function(mu, sigma) {
      exp(mu)
    },

    "LO" = function(mu, sigma) {
      mu
    },

    "WEI" = function(mu, sigma) {
      mu * log(2)^(1 / sigma)
    },

    "WEI3" = function(mu, sigma) {
      lambda <- mu / gamma(1 + 1 / sigma)

      lambda * log(2)^(1 / sigma)
    },

    "GA" = function(mu, sigma) {
      stats::qgamma(
        0.5,
        shape = 1 / sigma^2,
        scale = mu * sigma^2
      )
    },

    "IG" = function(mu, sigma) {
      if (!requireNamespace("statmod", quietly = TRUE)) {
        stop("Package 'statmod' is required for the IG family.")
      }

      statmod::qinvgauss(
        0.5,
        mean = mu,
        dispersion = sigma^2
      )
    },

    stop(sprintf(
      "Family '%s' is not supported.",
      fam
    ))
  )

  # Median prediction for one coefficient vector
  pred_median <- function(beta, data_eval) {

    X_mu <- stats::model.matrix(
      m$terms$mu,
      data = data_eval
    )

    X_sigma <- stats::model.matrix(
      m$terms$sigma,
      data = data_eval
    )

    n_mu    <- ncol(X_mu)
    n_sigma <- ncol(X_sigma)

    if (length(beta) != n_mu + n_sigma) {
      stop(
        "Coefficient vector does not match the mu and sigma ",
        "design matrices."
      )
    }

    beta_mu <- beta[
      seq_len(n_mu)
    ]

    beta_sigma <- beta[
      n_mu + seq_len(n_sigma)
    ]

    mu <- inv_mu(
      as.numeric(
        X_mu %*% beta_mu
      )
    )

    sigma <- inv_sigma(
      as.numeric(
        X_sigma %*% beta_sigma
      )
    )

    median_fn(
      mu,
      sigma
    )
  }

  # Identify categorical variables in the mu model
  model_vars <- all.vars(
    stats::formula(m$terms$mu)
  )

  model_vars <- intersect(
    model_vars,
    names(data_used)
  )

  is_categorical <- vapply(
    model_vars,
    function(v) {
      is.factor(data_used[[v]]) ||
        is.character(data_used[[v]]) ||
        is.logical(data_used[[v]])
    },
    logical(1)
  )

  categorical_vars <- model_vars[
    is_categorical
  ]

  if (is.null(variables)) {

    variables <- categorical_vars

  } else {

    missing_vars <- setdiff(
      variables,
      names(data_used)
    )

    if (length(missing_vars) > 0L) {
      stop(
        "Variables not found in the data: ",
        paste(
          missing_vars,
          collapse = ", "
        )
      )
    }

    noncategorical <- variables[
      !vapply(
        variables,
        function(v) {
          is.factor(data_used[[v]]) ||
            is.character(data_used[[v]]) ||
            is.logical(data_used[[v]])
        },
        logical(1)
      )
    ]

    if (length(noncategorical) > 0L) {
      stop(
        "The following variables are not categorical: ",
        paste(
          noncategorical,
          collapse = ", "
        ),
        ". Convert binary numeric variables to factors before using them."
      )
    }
  }

  if (length(variables) == 0L) {
    stop(
      "No categorical covariates were found in the mu model."
    )
  }


  # Simulate coefficients
  beta_draws <- MASS::mvrnorm(
    n = B,
    mu = b_hat,
    Sigma = V_hat
  )

  alpha <- 1 - conf_level

  result_list  <- list()
  result_index <- 1L

  # Standardized medians for every level
  for (v in variables) {

    x <- data_used[[v]]

    # Determine levels
    if (is.factor(x)) {

      levels_v <- levels(x)

    } else if (is.character(x)) {

      levels_v <- levels(
        factor(x)
      )

    } else if (is.logical(x)) {

      levels_v <- c(
        FALSE,
        TRUE
      )

      levels_v <- levels_v[
        levels_v %in% unique(x)
      ]
    }

    if (length(levels_v) < 2L) {
      warning(
        sprintf(
          "Variable '%s' has fewer than two observed levels and was skipped.",
          v
        )
      )

      next
    }

    for (lev in levels_v) {

      data_level <- data_used

      # Set all observations to the category of interest while retaining the original factor structure
      if (is.factor(x)) {

        data_level[[v]] <- factor(
          rep(
            lev,
            nrow(data_level)
          ),
          levels = levels(x)
        )

      } else if (is.character(x)) {

        all_levels <- levels(
          factor(x)
        )

        data_level[[v]] <- factor(
          rep(
            lev,
            nrow(data_level)
          ),
          levels = all_levels
        )

      } else if (is.logical(x)) {

        data_level[[v]] <- rep(
          as.logical(lev),
          nrow(data_level)
        )
      }


      # Point estimate from the original fitted coefficients
      individual_medians_hat <- pred_median(
        b_hat,
        data_level
      )

      estimate_hat <- mean(
        individual_medians_hat,
        na.rm = TRUE
      )


      # Simulation-based uncertainty
      simulated_medians <- vapply(
        seq_len(B),
        function(b) {

          individual_medians <- pred_median(
            beta_draws[b, ],
            data_level
          )

          mean(
            individual_medians,
            na.rm = TRUE
          )
        },
        numeric(1)
      )



      result_list[[result_index]] <- data.frame(
        Variable = v,
        Level = as.character(lev),
        Estimate = estimate_hat,
        SE = stats::sd(
          simulated_medians,
          na.rm = TRUE
        ),
        ci_lower = as.numeric(
          stats::quantile(
            simulated_medians,
            probs = alpha / 2,
            na.rm = TRUE
          )
        ),
        ci_upper = as.numeric(
          stats::quantile(
            simulated_medians,
            probs = 1 - alpha / 2,
            na.rm = TRUE
          )
        ),
        stringsAsFactors = FALSE
      )

      result_index <- result_index + 1L
    }
  }

  if (length(result_list) == 0L) {
    stop(
      "No median survival predictions could be calculated."
    )
  }

  out <- do.call(
    rbind,
    result_list
  )

  rownames(out) <- NULL


  if (print) {

    cat(sprintf(
      "\n  Median survival by category\n"
    ))

    family_name <- if (!is.null(object$best_name)) {
      object$best_name
    } else {
      fam
    }

    cat(sprintf(
      "  Family: %s\n",
      family_name
    ))

    cat(
      "  ",
      strrep("-", 66),
      "\n",
      sep = ""
    )

    if (length(unique(out$Variable)) == 1L) {

      cat(sprintf(
        "  %-20s %10s %10s %10s %10s\n",
        "Category",
        "Estimate",
        "SE",
        "CI lower",
        "CI upper"
      ))

      cat(
        "  ",
        strrep("-", 66),
        "\n",
        sep = ""
      )

      for (i in seq_len(nrow(out))) {

        r <- out[i, ]

        cat(sprintf(
          "  %-20s %10.4f %10.4f %10.4f %10.4f\n",
          r$Level,
          r$Estimate,
          r$SE,
          r$ci_lower,
          r$ci_upper
        ))
      }

    } else {

      cat(sprintf(
        "  %-18s %-18s %10s %10s %10s %10s\n",
        "Variable",
        "Level",
        "Estimate",
        "SE",
        "CI lower",
        "CI upper"
      ))

      cat(
        "  ",
        strrep("-", 78),
        "\n",
        sep = ""
      )

      for (i in seq_len(nrow(out))) {

        r <- out[i, ]

        cat(sprintf(
          "  %-18s %-18s %10.4f %10.4f %10.4f %10.4f\n",
          r$Variable,
          r$Level,
          r$Estimate,
          r$SE,
          r$ci_lower,
          r$ci_upper
        ))
      }
    }
  }

  invisible(out)
}




#' Print family comparison
#'
#' @param x An object of class \code{"easySurv_ic_table"}.
#' @param ... Additional arguments.
#'
#' @export
print.easySurv_ic_table <- function(x, ...) {

  ic <- attr(x, "ic")
  fam_names <- attr(x, "family_names")
  fam_strings <- attr(x, "family_strings")

  for (fs in names(x)) {

    readable <- fam_names[
      match(fs, fam_strings)
    ]

    if (is.na(readable)) {
      readable <- fs
    }

    cat(
      ".. ",
      readable,
      " family\n",
      sep = ""
    )

    cat(
      ".. .. ",
      ic,
      " = ",
      sprintf("%.3f", x[[fs]]),
      "\n",
      sep = ""
    )
  }

  best_fs <- names(x)[1L]

  best_read <- fam_names[
    match(best_fs, fam_strings)
  ]

  if (is.na(best_read)) {
    best_read <- best_fs
  }

  cat(sprintf(
    "\n--- Best distribution: %s | %s = %.4f ---\n",
    best_read,
    ic,
    x[[1L]]
  ))

  invisible(x)
}
