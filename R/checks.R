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
