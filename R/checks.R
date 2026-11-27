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

check_one_per_row <- function(x, n, arg, call = rlang::caller_env()) {
  if (length(x) != n) {
    cli::cli_abort(
      "{.arg {arg}} must have one value per row of {.arg data} ({n}),
       not {length(x)}.",
      call = call
    )
  }
  invisible(NULL)
}

check_time <- function(x, n, arg = "time", call = rlang::caller_env()) {
  if (!is.numeric(x)) {
    rlang::stop_input_type(x, "a numeric vector", arg = arg, call = call)
  }
  check_one_per_row(x, n, arg = arg, call = call)
  if (any(x < 0, na.rm = TRUE)) {
    cli::cli_abort("{.arg {arg}} must not be negative.", call = call)
  }
  invisible(NULL)
}

check_event <- function(x, n, arg = "event", call = rlang::caller_env()) {
  if (is.numeric(x)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a logical vector, not {.obj_type_friendly {x}}.",
        "i" = "Use an expression that is {.code TRUE} for events, such as
               {.code {arg} = CNSR == 0}."
      ),
      call = call
    )
  }
  if (!is.logical(x)) {
    rlang::stop_input_type(x, "a logical vector", arg = arg, call = call)
  }
  check_one_per_row(x, n, arg = arg, call = call)
  invisible(NULL)
}

check_group <- function(x, n, arg = "group", call = rlang::caller_env()) {
  if (!is.factor(x) && !is.character(x)) {
    rlang::stop_input_type(
      x,
      "a factor or a character vector",
      arg = arg,
      call = call
    )
  }
  check_one_per_row(x, n, arg = arg, call = call)
  invisible(NULL)
}
