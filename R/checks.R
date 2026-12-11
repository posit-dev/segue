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

check_one_per_row <- function(
  x,
  n,
  ...,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (length(x) == n) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    "{.arg {arg}} must have one value per row of {.arg data} ({n}),
     not {length(x)}.",
    ...,
    call = call
  )
}

check_time <- function(
  x,
  ...,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!missing(x) && is.numeric(x)) {
    if (any(x < 0, na.rm = TRUE)) {
      cli::cli_abort(
        "{.arg {arg}} can't contain negative values.",
        ...,
        call = call
      )
    }
    if (any(is.infinite(x))) {
      cli::cli_abort(
        "{.arg {arg}} can't contain infinite values.",
        ...,
        call = call
      )
    }
    return(invisible(NULL))
  }
  rlang::stop_input_type(x, "a numeric vector", ..., arg = arg, call = call)
}

# Like `check_logical()`, with a hint for the common mistake of passing a
# numeric censoring indicator such as `CNSR`.
check_event <- function(
  x,
  ...,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!missing(x) && is.numeric(x)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a logical vector, not {.obj_type_friendly {x}}.",
        "i" = "Use an expression that is {.code TRUE} for events, such as
               {.code {arg} = CNSR == 0}."
      ),
      ...,
      call = call
    )
  }
  check_logical(x, ..., arg = arg, call = call)
}

check_group <- function(
  x,
  ...,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!missing(x) && (is.factor(x) || is.character(x))) {
    return(invisible(NULL))
  }
  rlang::stop_input_type(
    x,
    c("a factor", "a character vector"),
    ...,
    arg = arg,
    call = call
  )
}
