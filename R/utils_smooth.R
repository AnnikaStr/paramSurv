.parse_smooth_terms <- function(model) {

  lines <- utils::capture.output(summary(model))

  smooth_start <- grep("^Smooth terms:", lines)

  if (length(smooth_start) == 0L) {
    return(NULL)
  }

  smooth_lines <- lines[(smooth_start + 1L):length(lines)]

  stop_idx <- grep("^\\*[-]+", smooth_lines)

  if (length(stop_idx) > 0L) {
    smooth_lines <- smooth_lines[
      seq_len(stop_idx[1L] - 1L)
    ]
  }

  smooth_lines <- trimws(smooth_lines)
  smooth_lines <- smooth_lines[nzchar(smooth_lines)]

  if (length(smooth_lines) < 2L) {
    return(NULL)
  }

  terms <- strsplit(
    smooth_lines[1L],
    "\\s+"
  )[[1L]]

  edf <- strsplit(
    smooth_lines[2L],
    "\\s+"
  )[[1L]]

  if (edf[1L] == "edf") {
    edf <- edf[-1L]
  }

  data.frame(
    Term = terms,
    EDF = as.numeric(edf),
    stringsAsFactors = FALSE
  )
}

.get_coefficient_table <- function(model) {

  lines <- capture.output(summary(model))

  parameters <- names(model$coefficients)

  result <- lapply(parameters, function(par) {

    coef_lines <- grep(
      sprintf("^\\s*%s\\.", par),
      lines,
      value = TRUE
    )

    if (length(coef_lines) == 0L) {
      return(NULL)
    }

    rows <- lapply(coef_lines, function(line) {

      parts <- strsplit(trimws(line), "\\s+")[[1]]
      parts <- parts[!grepl("^[*.]+$", parts)]

      term <- sub(
        sprintf("^%s\\.", par),
        "",
        parts[1]
      )

      if (grepl(
        "^(s|pb|ps|cs|lo|re|random)\\(",
        term
      )) {
        return(NULL)
      }

      p <- suppressWarnings(as.numeric(parts[5]))

      if (is.na(p) && grepl("^<", parts[5])) {
        p <- 0
      }

      data.frame(
        Component = toupper(par),
        Term = term,
        Estimate = as.numeric(parts[2]),
        SE = as.numeric(parts[3]),
        t = as.numeric(parts[4]),
        p = p,
        stringsAsFactors = FALSE
      )
    })

    rows <- Filter(Negate(is.null), rows)

    if (length(rows) == 0L) {
      return(NULL)
    }

    do.call(rbind, rows)
  })

  result <- Filter(Negate(is.null), result)

  if (length(result) == 0L) {
    return(NULL)
  }

  rownames_result <- do.call(rbind, result)
  rownames(rownames_result) <- NULL

  rownames_result
}
