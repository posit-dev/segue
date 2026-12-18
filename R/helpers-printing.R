report_missing_simple <- function(x) {
  if (is.null(x$data_characteristics$missing)) {
    return(invisible(x))
  }
  if (x$data_characteristics$missing == 0L) {
    cli::cli_inform("No missing values")
  } else {
    cli::cli_alert_info(
      "There {?was/were} {x$data_characteristics$missing} missing case{?s} that {?was/were} \\
      removed prior to analysis."
    )
  }
  return(invisible(x))
}

# The same text as report_missing_simple(), returned as a string so that print
# methods can write it to stdout with the rest of their output.
format_missing_simple <- function(x) {
  num_missing <- x$data_characteristics$missing
  if (is.null(num_missing)) {
    return(character(0))
  }
  if (num_missing == 0L) {
    return("No missing values")
  }
  cli::format_bullets_raw(
    c(
      i = cli::format_inline(
        "There {?was/were} {num_missing} missing case{?s} that {?was/were}
         removed prior to analysis."
      )
    )
  )
}

# Make another for case-wise deletion in a data frame
