#' Run an analysis for each subgroup of the data
#'
#' `compute_by()` splits the data into subgroups, runs an analysis call (such
#' as [numeric_rank_test()]) on each subgroup, and collects the results. This
#' is similar to the `by` statement in \pkg{SAS} procedures.
#'
#' @param expr A call to an analysis function that has a `data` argument. It
#'   is usually piped into `compute_by()`, as in the examples. The call is not
#'   run on the full data.
#' @param groups <[`tidy-select`][tidyselect::language]> One or more columns
#'   of the data that define the subgroups.
#' @param data A data frame. By default, the `data` argument of `expr` is
#'   used. When `data` is given, it replaces the data of `expr`.
#' @param simplify A single logical. If `TRUE`, the results are a tibble of the
#'   group columns and the [tidy()] results. See the Value section below.
#' @param verbose A single logical. If `TRUE`, the printed output, messages,
#'   and warnings of each subgroup are shown after the computations. When
#'   `simplify = FALSE`, the errors are shown too.
#'
#' @details
#'
#' For each subgroup, the `data` argument of `expr` is replaced with the rows
#' of the subgroup, and `expr` is evaluated in the environment where it was
#' written. The group columns are removed from each subgroup, so `expr` cannot
#' use them.
#'
#' The computations for each subgroup are run so that errors do not stop the
#' other subgroups. The errors, warnings, messages, and printed output of each
#' subgroup are kept and are not shown in the console unless
#' `verbose = TRUE`. Output from compiled code (such as C or Fortran) is not
#' captured.
#'
#' When `simplify = TRUE` and one or more subgroups fail, a note shows the
#' number of failures and the errors of the first five.
#'
#' @return
#'
#' When `simplify = TRUE`, a tibble with the group columns and the columns of
#' the [tidy()] results. A subgroup that failed has one row of missing
#' values. If all subgroups fail, the results for `simplify = FALSE` are
#' returned.
#'
#' When `simplify = FALSE`, a tibble with one row per subgroup, the group
#' columns, and these list columns:
#'   - `.subset`: The data for the subgroup.
#'   - `.object`: The object that `expr` returned, or `NULL` if it failed.
#'   - `.result`: The [tidy()] results of `.object`, or `NULL` if it failed.
#'   - `.error`: The error condition, or `NULL` if there was no error.
#'   - `.warnings`: A character vector of the warning messages.
#'   - `.messages`: A character vector of the messages.
#'   - `.output`: A character vector of the printed output.
#'
#' @examplesIf rlang::is_installed(c("coin", "modeldata"))
#' ad_data <- modeldata::ad_data
#'
#' numeric_rank_test(tau, group = Class, data = ad_data) |>
#'   compute_by(groups = c(Genotype))
#'
#' # All results, including errors, warnings, messages, and printed output:
#' numeric_rank_test(tau, group = Class, data = ad_data) |>
#'   compute_by(groups = c(Genotype), simplify = FALSE)
#' @export
compute_by <- function(
  expr,
  groups,
  data = NULL,
  simplify = TRUE,
  verbose = FALSE
) {
  rlang::check_bool(simplify)
  rlang::check_bool(verbose)
  expr_quo <- rlang::enquo(expr)
  env <- rlang::quo_get_env(expr_quo)
  call <- standardize_analysis_call(rlang::quo_get_expr(expr_quo), env)

  if (is.null(data)) {
    data <- rlang::eval_bare(call$data, env)
  }
  if (!is.data.frame(data)) {
    rlang::stop_input_type(data, "a data frame")
  }
  group_col <- select_multi_column(rlang::enquo(groups), data, "groups")

  # `.env$` keeps data columns named `call` or `env` from masking the locals
  res <- data |>
    dplyr::nest_by(!!!rlang::syms(group_col), .key = ".subset") |>
    dplyr::ungroup() |>
    dplyr::mutate(
      .captured = purrr::map(
        .data$.subset,
        \(x) capture_eval(eval_on_subset(.env$call, x, .env$env))
      ),
      .object = purrr::map(.data$.captured, "result"),
      .result = purrr::map(.data$.object, tidy_object),
      .error = purrr::map(.data$.captured, "error"),
      .warnings = purrr::map(.data$.captured, "warnings"),
      .messages = purrr::map(.data$.captured, "messages"),
      .output = purrr::map(.data$.captured, "output")
    ) |>
    dplyr::select(-dplyr::all_of(".captured"))

  if (verbose) {
    report_captured(res, group_col, show_errors = !simplify)
  }
  if (!simplify) {
    return(res)
  }

  failed <- !purrr::map_lgl(res$.error, is.null)
  all_failed <- all(failed)
  report_errors(res, group_col, all_failed = all_failed)
  if (all_failed) {
    return(res)
  }
  res |>
    dplyr::select(dplyr::all_of(c(group_col, ".result"))) |>
    dplyr::mutate(.result = fill_missing_results(.data$.result)) |>
    tidyr::unnest(cols = dplyr::all_of(".result"))
}

# Check the expression and name all its arguments, so that `data` can be
# found even when it is given by position.
standardize_analysis_call <- function(
  call,
  env,
  error_call = rlang::caller_env()
) {
  if (!rlang::is_call(call)) {
    # e.g. `res <- numeric_rank_test(...); res |> compute_by(...)`
    cli::cli_abort(
      "{.arg expr} must be a function call, not {.obj_type_friendly {call}}.",
      call = error_call
    )
  }
  # Works for `segue::foo` too
  fn <- rlang::eval_bare(call[[1]], env)
  call <- rlang::call_match(call, fn, defaults = FALSE)
  if (is.null(call$data)) {
    cli::cli_abort(
      "{.arg expr} must have a {.arg data} argument.",
      call = error_call
    )
  }
  call
}

# Replace `data` with a symbol bound in a child of the caller's environment,
# so the other arguments of the call resolve as before.
eval_on_subset <- function(call, subset, env) {
  call$data <- quote(.segue_subset)
  eval_env <- rlang::env(env, .segue_subset = subset)
  rlang::eval_bare(call, eval_env)
}

# Evaluate `expr` and collect what it returns, its error (as a condition
# object), and the text of its warnings, messages, and printed output. Nothing
# is shown in the console. On error, `result` is NULL.
capture_eval <- function(expr) {
  result <- NULL
  error <- NULL
  warnings <- character()
  messages <- character()

  output <- utils::capture.output(
    result <- tryCatch(
      withCallingHandlers(
        expr,
        warning = function(cnd) {
          warnings <<- c(warnings, conditionMessage(cnd))
          invokeRestart("muffleWarning")
        },
        message = function(cnd) {
          msg <- sub("\n$", "", conditionMessage(cnd))
          messages <<- c(messages, msg)
          invokeRestart("muffleMessage")
        }
      ),
      error = function(cnd) {
        error <<- cnd
        NULL
      }
    )
  )

  list(
    result = result,
    error = error,
    warnings = warnings,
    messages = messages,
    output = output
  )
}

tidy_object <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  tidy(x)
}

# Replace each NULL tidy result (a failed subgroup) with a one-row tibble of
# missing values that has the same columns and types as the first non-NULL
# result. At least one result must be non-NULL.
fill_missing_results <- function(results) {
  is_missing <- purrr::map_lgl(results, is.null)
  template <- results[!is_missing][[1]]
  missing_row <- template[NA_integer_, , drop = FALSE]
  results[is_missing] <- list(missing_row)
  results
}

# One label per row, e.g. "Genotype = E2E3, Class = Impaired"
group_labels <- function(res, group_col) {
  group_col |>
    purrr::map(\(col) paste0(col, " = ", as.character(res[[col]]))) |>
    purrr::reduce(\(a, b) paste(a, b, sep = ", "))
}

# Write a note with the number of failed subgroups, then the error for each of
# the first `max_show` of them under a rule with the subgroup's label.
report_errors <- function(res, group_col, all_failed = FALSE, max_show = 5) {
  failed <- !purrr::map_lgl(res$.error, is.null)
  num_failed <- sum(failed)
  if (num_failed == 0) {
    return(invisible())
  }
  num_total <- nrow(res)

  labels <- group_labels(res, group_col)[failed]
  msgs <- purrr::map_chr(
    res$.error[failed],
    \(cnd) gsub("\\s+", " ", conditionMessage(cnd))
  )
  shown <- seq_len(min(num_failed, max_show))

  header <- "{num_failed} of the {num_total} subgroups failed and
     {cli::qty(num_failed)}{?has/have} missing results."
  if (all_failed) {
    header <- "All {num_total} subgroups failed, so the results are not
      simplified."
  }
  cli::cli_inform(header)
  cli::cli_text("")

  # Interpolating with "{...}" keeps cli from parsing braces in the text
  for (i in shown) {
    label <- labels[i]
    msg <- msgs[i]
    cli::cli_rule(left = "{label}")
    cli::cli_inform(c("x" = "{msg}"))
  }
  cli::cli_rule()
  cli::cli_text("")

  if (num_failed > max_show) {
    cli::cli_inform(c("i" = "Only the first {max_show} errors are shown."))
  }
  if (!all_failed) {
    cli::cli_inform(c(
      "i" = "Use {.code simplify = FALSE} to see all errors, warnings,
             messages, and printed output."
    ))
  }
  invisible()
}

# Show the printed output, messages, and warnings (and optionally the errors)
# of each subgroup, under a rule with the subgroup's label.
report_captured <- function(res, group_col, show_errors = FALSE) {
  labels <- group_labels(res, group_col)
  any_shown <- FALSE
  for (i in seq_len(nrow(res))) {
    output <- res$.output[[i]]
    messages <- res$.messages[[i]]
    warnings <- res$.warnings[[i]]
    error <- res$.error[[i]]
    if (!show_errors) {
      error <- NULL
    }
    num_items <- length(output) +
      length(messages) +
      length(warnings) +
      length(error)
    if (num_items == 0) {
      next
    }

    if (!any_shown) {
      cli::cli_text("")
      any_shown <- TRUE
    }
    label <- labels[i]
    cli::cli_rule(left = "{label}")
    if (length(output) > 0) {
      cli::cli_verbatim(output)
    }
    for (msg in messages) {
      cli::cli_inform(c("i" = "{msg}"))
    }
    for (wrn in warnings) {
      cli::cli_inform(c("!" = "Warning: {wrn}"))
    }
    if (!is.null(error)) {
      err <- conditionMessage(error)
      cli::cli_inform(c("x" = "Error: {err}"))
    }
  }
  if (any_shown) {
    cli::cli_rule()
    cli::cli_text("")
  }
  invisible()
}
