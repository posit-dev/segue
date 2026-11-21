# Returns the name of the one column of `data` that the tidyselect quosure
# `quo` selects.
select_single_column <- function(quo, data, arg, call = rlang::caller_env()) {
  pos <- tidyselect::eval_select(
    quo,
    data,
    allow_rename = FALSE,
    error_call = call
  )
  if (length(pos) != 1) {
    cli::cli_abort(
      "{.arg {arg}} must select exactly one column of {.arg data}, not
       {length(pos)}.",
      call = call
    )
  }
  names(pos)
}

# Returns the names of the one or more columns of `data` that the tidyselect
# quosure `quo` selects.
select_multi_column <- function(quo, data, arg, call = rlang::caller_env()) {
  pos <- tidyselect::eval_select(
    quo,
    data,
    allow_rename = FALSE,
    error_call = call
  )
  if (length(pos) == 0) {
    cli::cli_abort(
      "{.arg {arg}} must select at least one column of {.arg data}.",
      call = call
    )
  }
  names(pos)
}
