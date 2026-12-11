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

# Checks for data-masked arguments. `label` is what the user wrote for `arg`,
# e.g. `AVAL` or `CNSR == 0`, so that errors point to the expression to fix.

check_one_per_row <- function(
  x,
  n,
  label,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (length(x) == n) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "{.arg {arg}} must have one value per row of {.arg data}.",
      "x" = "{.code {label}} has {length(x)} value{?s}, but {.arg data} has
             {n} row{?s}."
    ),
    call = call
  )
}

check_time <- function(
  x,
  label,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!is.numeric(x)) {
    cli::cli_abort(
      "{.arg {arg}} ({.code {label}}) must be a numeric vector, not
       {.obj_type_friendly {x}}.",
      call = call
    )
  }
  if (any(x < 0, na.rm = TRUE)) {
    cli::cli_abort(
      "{.arg {arg}} ({.code {label}}) can't contain negative values.",
      call = call
    )
  }
  if (any(is.infinite(x))) {
    cli::cli_abort(
      "{.arg {arg}} ({.code {label}}) can't contain infinite values.",
      call = call
    )
  }
  invisible(NULL)
}

# `event` takes the codes of `survival::Surv()`, which decides what is valid.
# ADaM's `CNSR` has the opposite coding (0 for events), so passing it directly
# swaps events and censored observations.
check_event <- function(
  x,
  label,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!is.logical(x) && !is.numeric(x)) {
    cli::cli_abort(
      "{.arg {arg}} ({.code {label}}) must be a logical or numeric vector,
       not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  if (identical(label, "CNSR")) {
    cli::cli_warn(
      c(
        "{.arg {arg}} is {.code CNSR}, which ADaM codes as 0 for events, the
         opposite of {.arg {arg}}.",
        "i" = "Did you mean {.code {arg} = CNSR == 0}?"
      ),
      call = call
    )
  }
  invisible(NULL)
}

check_grouping <- function(
  x,
  label,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!is.factor(x) && !is.character(x)) {
    cli::cli_abort(
      "{.arg {arg}} ({.code {label}}) must be a factor or character vector,
       not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  invisible(NULL)
}

# `labels` are what the user wrote for the columns of `x`, e.g. `AVAL` or
# `CNSR == 0`.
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
