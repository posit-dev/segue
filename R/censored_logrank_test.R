#' Log-Rank Test for Censored Outcomes
#'
#' Compares the survival of each treatment arm with a reference arm, using a
#' log-rank test. This is a wrapper around [survival::survdiff()] that takes a
#' data frame and its columns.
#'
#' With more than two arms, each arm is compared with the reference arm in a
#' separate test that uses only the rows of those two arms. The p-values are
#' not adjusted for multiple comparisons.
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
#'   arms are compared against. The default `NULL` uses the first level.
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
  # Capture the expression before `data` is evaluated.
  data_expr <- rlang::enexpr(data)
  rlang::check_dots_empty()
  if (!is.data.frame(data)) {
    rlang::stop_input_type(data, "a data frame")
  }
  alternative <- rlang::arg_match(alternative)
  weights <- rlang::arg_match(weights)
  rho <- switch(weights, log_rank = 0, peto_peto = 1)
  time <- rlang::enquo(time)
  event <- rlang::enquo(event)
  group <- rlang::enquo(group)

  time_vec <- rlang::eval_tidy(time, data)
  check_time(time_vec, nrow(data))
  event_vec <- rlang::eval_tidy(event, data)
  check_event(event_vec, nrow(data))
  group_vec <- rlang::eval_tidy(group, data)
  check_group(group_vec, nrow(data))
  strata <- names(tidyselect::eval_select(rlang::enquo(strata), data))

  # `survdiff()` drops incomplete rows itself. Drop them here too, for the
  # counts and the levels of `group`.
  complete <- !is.na(time_vec) &
    !is.na(event_vec) &
    !is.na(group_vec) &
    stats::complete.cases(data[strata])
  time_vec <- time_vec[complete]
  event_vec <- event_vec[complete]
  group_vec <- factor(group_vec[complete])
  if (nlevels(group_vec) < 2) {
    cli::cli_abort(
      "{.arg group} must have at least two groups with complete data, not
       {nlevels(group_vec)}."
    )
  }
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
  formula_env <- rlang::env(
    rlang::quo_get_env(time),
    Surv = survival::Surv,
    strata = survival::strata
  )
  formula <- eval(formula_expr, formula_env)

  # Each arm is compared against the reference arm. With more than two arms,
  # each comparison uses only the rows of those two arms.
  arms <- setdiff(levels(group_vec), reference_level)

  compare_arm <- function(arm) {
    code_r <- rlang::call2(
      "survdiff",
      .ns = "survival",
      formula_expr,
      data = data_expr
    )
    if (length(arms) > 1) {
      code_r$subset <- rlang::call2(
        "%in%",
        rlang::quo_get_expr(group),
        rlang::call2("c", reference_level, arm)
      )
    }
    code_r$rho <- rho

    to_eval <- code_r
    to_eval[[2]] <- formula
    to_eval$data <- data
    fit <- rlang::eval_bare(to_eval)
    fit$call <- code_r

    # `survdiff()` drops the other arms and keeps the order of the levels.
    # With strata, `obs` and `exp` have one column per stratum.
    k <- match(arm, intersect(levels(group_vec), c(reference_level, arm)))
    row <- tibble::tibble(
      group = arm,
      reference_level = reference_level,
      o_minus_e = rowSums(as.matrix(fit$obs - fit$exp))[k],
      variance = fit$var[k, k]
    )
    list(fit = fit, code_r = code_r, row = row)
  }
  comparisons <- lapply(arms, compare_arm)

  # ----------------------------------------------------------------------------

  tests <- purrr::list_rbind(lapply(comparisons, `[[`, "row"))
  tests$statistic <- tests$o_minus_e / sqrt(tests$variance)
  tests$p.value <- switch(
    alternative,
    two_sided = 2 * stats::pnorm(-abs(tests$statistic)),
    lesser = stats::pnorm(tests$statistic),
    greater = stats::pnorm(tests$statistic, lower.tail = FALSE)
  )

  new_segue(
    code = list(r = lapply(comparisons, `[[`, "code_r"), sas = list()),
    results = list(tests = tests, fits = lapply(comparisons, `[[`, "fit")),
    options = list(
      alternative = alternative,
      weights = weights,
      reference_level = reference_level,
      strata = strata
    ),
    data_characteristics = list(
      missing = sum(!complete),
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
