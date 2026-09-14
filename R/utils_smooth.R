.parse_smooth_terms <- function(model) {

  lines <- utils::capture.output(
    capture.output(summary(model))
  )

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
