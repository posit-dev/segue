new_segue <- function(
  code = list(),
  results = list(),
  options = list(),
  data_characteristics = list(),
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

  res <- list(
    code = code,
    results = results,
    options = options,
    data_characteristics = data_characteristics
  )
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
  purrr::map(x$results, \(res) broom::tidy(res, ...)) |> purrr::list_rbind()
}
