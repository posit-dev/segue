#' Log-Rank Test for Censored Outcomes
#'
#' Compares the survival of two groups with a log-rank test. This is a wrapper
#' around [survival::survdiff()] that takes a data frame and its columns.
#'
#' @param data A data frame.
#' @param time <[`data-masking`][rlang::args_data_masking]> The time to event
#'   or censoring, e.g. `AVAL`.
#' @param event <[`data-masking`][rlang::args_data_masking]> A logical
#'   expression that is `TRUE` for events and `FALSE` for censored
#'   observations, e.g. `CNSR == 0`.
#' @param group <[`data-masking`][rlang::args_data_masking]> The treatment
#'   group, e.g. `TRT01P`.
#' @param ... Not currently used.
#' @param strata <[`tidy-select`][tidyselect::language]> Columns that define
#'   the strata, e.g. `c(STRAT1, STRAT2)`. The default `NULL` gives an
#'   unstratified test.
#'
#' @return An object with classes `"censored_logrank_test"` and
#'   `"segue_object"` with elements
#'   - `code`: contains code in R and SAS for [translate()].
#'   - `results`: a list with `tests`, a tibble with one row per comparison,
#'     and `fits`, the [survival::survdiff()] results.
#'   - `data_characteristics`: characteristics of the data.
#'   - `options`: records options that were used by the function.
#' @seealso [survival::survdiff()]
#' @export
censored_logrank_test <- function(
  data,
  time,
  event,
  group,
  ...,
  strata = NULL
) {
  rlang::check_dots_empty()
  data_expr <- rlang::enexpr(data)
  time <- rlang::enquo(time)
  event <- rlang::enquo(event)
  group <- rlang::enquo(group)

  time_vec <- rlang::eval_tidy(time, data)
  event_vec <- rlang::eval_tidy(event, data)
  group_vec <- factor(rlang::eval_tidy(group, data))
  strata <- names(tidyselect::eval_select(rlang::enquo(strata), data))
  reference_level <- levels(group_vec)[1]

  # ----------------------------------------------------------------------------
  # The R code shows the data by its expression, e.g. `data = adtte`. To avoid
  # evaluating that expression twice, the evaluated call uses the data itself.

  rhs <- rlang::quo_get_expr(group)
  if (length(strata) > 0) {
    rhs <- rlang::call2(
      "+",
      rhs,
      rlang::call2("strata", !!!rlang::syms(strata))
    )
  }
  formula_expr <- rlang::call2(
    "~",
    rlang::call2(
      "Surv",
      rlang::quo_get_expr(time),
      rlang::quo_get_expr(event)
    ),
    rhs
  )
  code_r <- rlang::call2(
    "survdiff",
    .ns = "survival",
    formula_expr,
    data = data_expr,
    rho = 0
  )

  formula_env <- rlang::env(
    rlang::quo_get_env(time),
    Surv = survival::Surv,
    strata = survival::strata
  )
  fit <- rlang::eval_bare(rlang::call2(
    "survdiff",
    .ns = "survival",
    eval(formula_expr, formula_env),
    data = data,
    rho = 0
  ))
  fit$call <- code_r

  # ----------------------------------------------------------------------------

  # With strata, `obs` and `exp` have one column per stratum.
  k <- 2
  o_minus_e <- rowSums(as.matrix(fit$obs - fit$exp))[k]
  variance <- fit$var[k, k]
  statistic <- o_minus_e / sqrt(variance)

  tests <- tibble::tibble(
    group = levels(group_vec)[k],
    reference_level = reference_level,
    o_minus_e = o_minus_e,
    variance = variance,
    statistic = statistic,
    p.value = 2 * stats::pnorm(-abs(statistic))
  )

  new_segue(
    code = list(r = list(code_r), sas = list()),
    results = list(tests = tests, fits = list(fit)),
    options = list(reference_level = reference_level, strata = strata),
    data_characteristics = list(
      total = length(time_vec),
      events = vapply(split(event_vec, group_vec), sum, integer(1))
    ),
    classes = "censored_logrank_test"
  )
}

#' @export
tidy.censored_logrank_test <- function(x, ...) {
  x$results$tests
}
