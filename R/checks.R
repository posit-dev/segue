check_factor <- function(
  x,
  mult_lvls = TRUE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!is.factor(x)) {
    rlang::stop_input_type(x, "a factor", arg = arg, call = call)
  }
  if (mult_lvls && length(levels(x)) < 2) {
    cli::cli_abort(
      "Argument {.arg {arg}} should be a {.cls factor} with at least two levels.",
      call = call
    )
  }
  invisible(NULL)
}

# Returns the validated level (or the first level when `lvl` is `NULL`).
check_level <- function(
  lvl,
  y,
  arg = rlang::caller_arg(lvl),
  call = rlang::caller_env()
) {
  lvls <- levels(y)
  if (is.null(lvl)) {
    return(lvls[1])
  }
  if (!rlang::is_string(lvl) || is.na(lvl)) {
    rlang::stop_input_type(
      lvl,
      "a single character value",
      arg = arg,
      call = call
    )
  }
  if (!lvl %in% lvls) {
    cli::cli_abort(
      "Argument {.arg {arg}} must be one of {.val {lvls}}.",
      call = call
    )
  }
  lvl
}

# Returns the names of the columns of `data` that the tidyselect quosure `quo`
# selects, after checking that there are between `min` and `max` of them.
select_columns <- function(
  quo,
  data,
  arg,
  min = 1,
  max = 1,
  call = rlang::caller_env()
) {
  pos <- tidyselect::eval_select(
    quo,
    data,
    allow_rename = FALSE,
    error_call = call
  )
  num_cols <- length(pos)
  if (num_cols < min || num_cols > max) {
    if (min == max) {
      expected <- cli::format_inline("exactly {min} column{?s}")
    } else if (is.infinite(max)) {
      expected <- cli::format_inline("at least {min} column{?s}")
    } else {
      expected <- cli::format_inline("between {min} and {max} columns")
    }
    cli::cli_abort(
      "{.arg {arg}} must select {expected} of {.arg data}, not {num_cols}.",
      call = call
    )
  }
  names(pos)
}

check_numeric_column <- function(x, col, arg, call = rlang::caller_env()) {
  if (!is.numeric(x)) {
    cli::cli_abort(
      "The {.arg {arg}} column {.field {col}} must be numeric, not
       {.obj_type_friendly {x}}.",
      call = call
    )
  }
  invisible(NULL)
}

check_whole_number_column <- function(x, col, arg, call = rlang::caller_env()) {
  check_numeric_column(x, col, arg, call = call)
  if (!rlang::is_integerish(x)) {
    cli::cli_abort(
      "The {.arg {arg}} column {.field {col}} must contain whole numbers.",
      call = call
    )
  }
  invisible(NULL)
}

check_grouping_column <- function(x, col, arg, call = rlang::caller_env()) {
  if (!is.factor(x) && !is.character(x)) {
    cli::cli_abort(
      "The {.arg {arg}} column {.field {col}} must be a factor or character
       vector, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  invisible(NULL)
}

check_factor_column <- function(x, col, arg, call = rlang::caller_env()) {
  if (!is.factor(x)) {
    cli::cli_abort(
      "The {.arg {arg}} column {.field {col}} must be a factor, not
       {.obj_type_friendly {x}}.",
      call = call
    )
  }
  invisible(NULL)
}

# Times to an event or to censoring: numeric, non-negative, and finite.
check_time_column <- function(x, col, arg, call = rlang::caller_env()) {
  check_numeric_column(x, col, arg, call = call)
  if (any(x < 0, na.rm = TRUE)) {
    cli::cli_abort(
      "The {.arg {arg}} column {.field {col}} can't contain negative values.",
      call = call
    )
  }
  if (any(is.infinite(x))) {
    cli::cli_abort(
      "The {.arg {arg}} column {.field {col}} can't contain infinite values.",
      call = call
    )
  }
  invisible(NULL)
}

# The event status of right-censored data: 0 for censored and 1 for an event.
check_event_column <- function(x, col, arg, call = rlang::caller_env()) {
  check_whole_number_column(x, col, arg, call = call)
  bad <- unique(x[!is.na(x) & !x %in% c(0, 1)])
  if (length(bad) > 0) {
    cli::cli_abort(
      c(
        "The {.arg {arg}} column {.field {col}} must contain only 0 (censored)
         and 1 (event).",
        "x" = "It contains {.val {sort(bad)}}."
      ),
      call = call
    )
  }
  invisible(NULL)
}

# `labels` are the names of the columns of `data` for the columns of `x`.
check_no_missing <- function(x, labels, call = rlang::caller_env()) {
  num_missing <- purrr::map_int(x, \(col) sum(is.na(col)))
  if (all(num_missing == 0)) {
    return(invisible(NULL))
  }
  details <- purrr::map2_chr(
    labels[num_missing > 0],
    num_missing[num_missing > 0],
    \(label, n) cli::format_inline("{.code {label}} has {n} missing value{?s}.")
  )
  cli::cli_abort(
    c(
      "The analysis variables can't contain missing values with
       {.code na_rm = FALSE}.",
      rlang::set_names(details, "x"),
      "i" = "Use {.code na_rm = TRUE} to remove the rows with missing values."
    ),
    call = call
  )
}
