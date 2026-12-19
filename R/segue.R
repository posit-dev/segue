#' segue objects
#'
#' @description
#' The analysis functions in segue, such as [bin_prop_test()] and
#' [numeric_rank_test()], return a segue object. A segue object is a list with
#' two classes: the name of the function that made it and `"segue_object"`,
#' for example `c("bin_prop_test", "segue_object")`.
#'
#' @section Elements:
#' - `code`: A list with two elements, which [translate()] prints:
#'   - `r`: A list of calls to the \pkg{R} functions that computed the
#'     results, one per analysis, or an empty list when there is no \pkg{R}
#'     equivalent.
#'   - `sas`: A list with one list of arguments to [sas_proc()] per
#'     \pkg{SAS} procedure, or an empty list when there is no \pkg{SAS}
#'     equivalent. The code uses placeholders, such as `&dsn` and `&var`, for
#'     the names of the data set and the variables.
#' - `results`: A list with one element per call in `code$r`: the object from
#'   the \pkg{R} function, as it was returned. For example, an `htest` list
#'   from [stats::binom.test()] or an S4 object from \pkg{coin}. Some
#'   functions adjust these results in their [tidy()] method. The help page of
#'   each function describes these adjustments.
#' - `options`: A named list of the option values that the function used. The
#'   names are the argument names of the segue function, not of the \pkg{R}
#'   function that computed the results.
#' - `data_characteristics`: A named list that describes the data after the
#'   missing values are removed. It always has `missing`, the number of
#'   observations or rows that were removed because of missing values. The
#'   other elements depend on the function, such as `events` and `total` for
#'   [bin_prop_test()].
#' - `ptype` (only some functions, such as [censored_survival_table()]): A data
#'   frame with no rows and the analysis columns of the data, which keeps their
#'   types and factor levels. The [tidy()] method uses it to give its columns
#'   the same types.
#'
#' @section Methods:
#' - `print()`: Shows a short description of the analysis and the number of
#'   missing values that were removed.
#' - [tidy()]: Returns the results as a tibble. An `alternative` column uses
#'   the values that the segue functions take, such as `"two_sided"`, not the
#'   values of \pkg{stats}, such as `"two.sided"`.
#' - [translate()]: Shows the \pkg{R} and \pkg{SAS} code for the analysis.
#'
#' @examples
#' if (rlang::is_installed("modeldata")) {
#'   res <- bin_prop_test(modeldata::ad_data$Class)
#'   print(class(res))
#'   print(names(res))
#'   print(res$options)
#'   print(res$data_characteristics)
#' }
#' @name segue_object
NULL

new_segue <- function(
  code = list(),
  results = list(),
  options = list(),
  data_characteristics = list(),
  ptype = NULL,
  classes = NULL,
  call = rlang::caller_env()
) {
  if (!is.list(code)) {
    cli::cli_abort("The {.arg code} argument should be a list.", call = call)
  }
  cl_nms <- names(code)
  if (!identical(cl_nms, c("r", "sas"))) {
    cli::cli_abort(
      "The {.arg code} argument should be a list with elements named {.val r}
       and {.val sas}.",
      call = call
    )
  }
  if (!is.list(code$r)) {
    cli::cli_abort(
      "The {.val r} element of {.arg code} should be a list of calls,
       not {.obj_type_friendly {code$r}}.",
      call = call
    )
  }
  for (cl in code$r) {
    if (!rlang::is_call(cl)) {
      cli::cli_abort(
        "Each element of {.code code$r} should be a call,
         not {.obj_type_friendly {cl}}.",
        call = call
      )
    }
  }
  if (!is.list(code$sas)) {
    cli::cli_abort(
      "The {.val sas} element of {.arg code} should be a list,
       not {.obj_type_friendly {code$sas}}.",
      call = call
    )
  }
  for (proc_args in code$sas) {
    if (!is.list(proc_args)) {
      cli::cli_abort(
        "Each element of {.code code$sas} should be a list of {.fn sas_proc}
         arguments, not {.obj_type_friendly {proc_args}}.",
        call = call
      )
    }
  }

  if (!is.list(options)) {
    cli::cli_abort(
      "The {.arg options} argument should be a list,
       not {.obj_type_friendly {options}}.",
      call = call
    )
  }

  if (!rlang::is_bare_list(results)) {
    cli::cli_abort(
      "The {.arg results} argument should be a list,
       not {.obj_type_friendly {results}}.",
      call = call
    )
  }
  if (length(results) != length(code$r)) {
    cli::cli_abort(
      "The {.arg results} argument should have one element per call in
       {.code code$r} ({length(code$r)}), not {length(results)}.",
      call = call
    )
  }

  if (!is.list(data_characteristics)) {
    cli::cli_abort(
      "The {.arg data_characteristics} argument should be a list,
       not {.obj_type_friendly {data_characteristics}}.",
      call = call
    )
  }

  if (!is.null(ptype) && !is.data.frame(ptype)) {
    cli::cli_abort(
      "The {.arg ptype} argument should be a data frame or {.code NULL},
       not {.obj_type_friendly {ptype}}.",
      call = call
    )
  }

  res <- list(
    code = code,
    results = results,
    options = options,
    data_characteristics = data_characteristics
  )
  if (!is.null(ptype)) {
    res$ptype <- ptype[0, , drop = FALSE]
  }
  class(res) <- c(classes, "segue_object")
  res
}

# ------------------------------------------------------------------------------

#' Turn a segue Object into a Tidy Tibble
#'
#' This method tidies the original results, if it can, with one row per
#' result.
#'
#' @inheritParams generics::tidy
#'
#' @return A tibble.
#' @examples
#' if (rlang::is_installed("modeldata")) {
#'   cog_ability <- modeldata::ad_data$Class
#'   test_res <- bin_prop_test(cog_ability)
#'   print(tidy(test_res))
#' }
#' @export
tidy.segue_object <- function(x, ...) {
  purrr::map(x$results, \(res) broom::tidy(res, ...)) |>
    purrr::list_rbind() |>
    tidy_alternative()
}
