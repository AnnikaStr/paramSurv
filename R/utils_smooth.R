.parse_smooth_terms <- function(model) {

  specials <- summary(model)$specials

  if (length(specials) == 0L) {
    return(NULL)
  }

  result <- lapply(names(specials), function(par) {
    mat <- as.matrix(specials[[par]])

    if (nrow(mat) == 0L || !"edf" %in% colnames(mat)) {
      return(NULL)
    }

    data.frame(
      Parameter = par,
      Term = rownames(mat),
      EDF = as.numeric(mat[, "edf"]),
      stringsAsFactors = FALSE
    )
  })

  result <- Filter(Negate(is.null), result)

  if (length(result) == 0L) {
    return(NULL)
  }

  df <- do.call(rbind, result)
  rownames(df) <- NULL

  df
}

.get_coefficient_table <- function(model) {

  s <- summary(model)

  coef_list <- s$coefficients

  result <- lapply(names(coef_list), function(par) {
    mat <- as.matrix(coef_list[[par]])

    data.frame(
      Component = toupper(par),
      Term = rownames(mat),
      Estimate = unname(mat[, 1]),
      SE = unname(mat[, 2]),
      t = unname(mat[, 3]),
      p = unname(mat[, 4]),
      stringsAsFactors = FALSE
    )
  })

  df <- do.call(rbind, result)
  rownames(df) <- NULL

  df
}
