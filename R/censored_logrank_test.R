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
#' @param reference_level A single string: the level of `group` that the other
#'   arm is compared against. The default `NULL` uses the first level.
#' @param alternative The alternative hypothesis, one of:
#'   - `"two_sided"`: the hazards differ.
#'   - `"lesser"`: the arm has a lower hazard than the reference arm.
#'   - `"greater"`: the arm has a higher hazard than the reference arm.
#' @param weights The weights for the event times, one of:
#'   - `"log_rank"`: equal weights, the standard log-rank test
#'     (`survdiff(rho = 0)`).
#'   - `"peto_peto"`: weights by the Kaplan-Meier estimate of survival, which
#'     emphasizes early differences (`survdiff(rho = 1)`). This is the
#'     Fleming-Harrington G(1, 0) test, i.e. SAS `TEST=FLEMING(1,0)` in
#'     `PROC LIFETEST`, *not* SAS `TEST=PETO`.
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
  strata = NULL,
  reference_level = NULL,
  alternative = c("two_sided", "lesser", "greater"),
  weights = c("log_rank", "peto_peto")
) {
  rlang::check_dots_empty()
  alternative <- rlang::arg_match(alternative)
  weights <- rlang::arg_match(weights)
  rho <- switch(weights, log_rank = 0, peto_peto = 1)
  data_expr <- rlang::enexpr(data)
  time <- rlang::enquo(time)
  event <- rlang::enquo(event)
  group <- rlang::enquo(group)

  time_vec <- rlang::eval_tidy(time, data)
  event_vec <- rlang::eval_tidy(event, data)
  group_vec <- factor(rlang::eval_tidy(group, data))
  strata <- names(tidyselect::eval_select(rlang::enquo(strata), data))
  reference_level <- check_level(reference_level, group_vec)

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
    rho = rho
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
    rho = rho
  ))
  fit$call <- code_r

  # ----------------------------------------------------------------------------

  # With strata, `obs` and `exp` have one column per stratum.
  k <- which(levels(group_vec) != reference_level)
  o_minus_e <- rowSums(as.matrix(fit$obs - fit$exp))[k]
  variance <- fit$var[k, k]
  statistic <- o_minus_e / sqrt(variance)

  tests <- tibble::tibble(
    group = levels(group_vec)[k],
    reference_level = reference_level,
    o_minus_e = o_minus_e,
    variance = variance,
    statistic = statistic,
    p.value = switch(
      alternative,
      two_sided = 2 * stats::pnorm(-abs(statistic)),
      lesser = stats::pnorm(statistic),
      greater = stats::pnorm(statistic, lower.tail = FALSE)
    )
  )

  new_segue(
    code = list(r = list(code_r), sas = list()),
    results = list(tests = tests, fits = list(fit)),
    options = list(
      alternative = alternative,
      weights = weights,
      reference_level = reference_level,
      strata = strata
    ),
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
