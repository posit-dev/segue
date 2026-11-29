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
#' @param na_action A function that handles missing values, passed to the
#'   `na.action` argument of [survival::survdiff()]. The default
#'   [stats::na.omit()] removes incomplete rows, no matter what the global
#'   `na.action` option is.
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
  weights = c("log_rank", "peto_peto"),
  na_action = stats::na.omit
) {
  # Capture the expressions before the arguments are evaluated.
  data_expr <- rlang::enexpr(data)
  time_quo <- rlang::enquo(time)
  event_quo <- rlang::enquo(event)
  group_quo <- rlang::enquo(group)
  strata_quo <- rlang::enquo(strata)
  na_action_expr <- rlang::enexpr(na_action)

  rlang::check_dots_empty()
  rlang::check_data_frame(data)
  alternative <- rlang::arg_match(alternative)
  weights <- rlang::arg_match(weights)
  rho <- switch(weights, log_rank = 0, peto_peto = 1)
  check_function(na_action)

  time <- rlang::eval_tidy(time_quo, data)
  check_time(time)
  check_one_per_row(time, nrow(data))
  event <- rlang::eval_tidy(event_quo, data)
  check_event(event)
  check_one_per_row(event, nrow(data))
  group <- rlang::eval_tidy(group_quo, data)
  check_group(group)
  check_one_per_row(group, nrow(data))
  strata <- names(tidyselect::eval_select(strata_quo, data))

  # `survdiff()` applies `na_action` itself. Apply it here too, for the counts
  # and the levels of `group`.
  analysis <- na_action(data.frame(
    .time = time,
    .event = event,
    .group = group,
    data[strata]
  ))
  time <- analysis$.time
  event <- analysis$.event
  group <- factor(analysis$.group)
  if (nlevels(group) < 2) {
    cli::cli_abort(
      "{.arg group} must have at least two groups with complete data, not
       {nlevels(group)}."
    )
  }
  reference_level <- check_level(reference_level, group)

  # ----------------------------------------------------------------------------
  # The R code shows the data by its expression, e.g. `data = adtte`. To avoid
  # evaluating that expression twice, the evaluated call uses the data itself.

  rhs <- rlang::quo_get_expr(group_quo)
  if (length(strata) > 0) {
    rhs <- rlang::call2(
      "+",
      rhs,
      rlang::call2("strata", !!!rlang::syms(strata))
    )
  }
  lhs <- rlang::call2(
    "Surv",
    rlang::quo_get_expr(time_quo),
    rlang::quo_get_expr(event_quo)
  )
  formula_expr <- rlang::call2("~", lhs, rhs)
  formula_env <- rlang::env(
    rlang::quo_get_env(time_quo),
    Surv = survival::Surv,
    strata = survival::strata
  )
  formula <- rlang::new_formula(lhs, rhs, env = formula_env)

  # SAS code for PROC LIFETEST. Expressions that aren't a single column get a
  # placeholder, such as `&time`.
  sas_group <- sas_column(rlang::quo_get_expr(group_quo), "&group")
  event_expr <- rlang::quo_get_expr(event_quo)
  sas_censor <- if (rlang::is_symbol(event_expr)) {
    paste0(rlang::as_string(event_expr), "(0)")
  } else {
    "&censor(&censor_values)"
  }
  sas_test <- switch(weights, log_rank = "logrank", peto_peto = "fleming(1,0)")
  sas_strata <- if (length(strata) > 0) {
    c(strata, "/", paste0("group=", sas_group))
  } else {
    c(sas_group, "/")
  }
  code_sas <- list(
    proc = "lifetest",
    data = sas_column(data_expr, "&dsn"),
    time = paste0(
      sas_column(rlang::quo_get_expr(time_quo), "&time"),
      "*",
      sas_censor
    ),
    strata = c(sas_strata, paste0("test=", sas_test))
  )

  # Each arm is compared against the reference arm. With more than two arms,
  # each comparison uses only the rows of those two arms.
  arms <- setdiff(levels(group), reference_level)

  compare_arm <- function(arm) {
    subset <- NULL
    if (length(arms) > 1) {
      subset <- list(
        subset = rlang::call2(
          "%in%",
          rlang::quo_get_expr(group_quo),
          rlang::call2("c", reference_level, arm)
        )
      )
    }
    code_r <- rlang::call2(
      "survdiff",
      .ns = "survival",
      formula_expr,
      data = data_expr,
      !!!subset,
      na.action = na_action_expr,
      rho = rho
    )
    fit <- rlang::eval_bare(rlang::call2(
      "survdiff",
      .ns = "survival",
      formula,
      data = data,
      !!!subset,
      na.action = na_action,
      rho = rho
    ))
    fit$call <- code_r

    if (length(arms) > 1) {
      code_sas$where <- paste0(
        sas_group,
        " in (",
        paste0("\"", c(reference_level, arm), "\"", collapse = ", "),
        ")"
      )
    }

    # `survdiff()` drops the other arms and keeps the order of the levels.
    # With strata, `obs` and `exp` have one column per stratum.
    k <- match(arm, intersect(levels(group), c(reference_level, arm)))
    row <- tibble::tibble(
      group = arm,
      reference_level = reference_level,
      o_minus_e = rowSums(as.matrix(fit$obs - fit$exp))[k],
      variance = fit$var[k, k]
    )
    list(fit = fit, code_r = code_r, code_sas = code_sas, row = row)
  }
  comparisons <- purrr::map(arms, compare_arm)

  # ----------------------------------------------------------------------------

  tests <- purrr::list_rbind(purrr::map(comparisons, "row"))
  tests$statistic <- tests$o_minus_e / sqrt(tests$variance)
  tests$p.value <- switch(
    alternative,
    two_sided = 2 * stats::pnorm(-abs(tests$statistic)),
    lesser = stats::pnorm(tests$statistic),
    greater = stats::pnorm(tests$statistic, lower.tail = FALSE)
  )

  new_segue(
    code = list(
      r = purrr::map(comparisons, "code_r"),
      sas = purrr::map(comparisons, "code_sas")
    ),
    results = list(tests = tests, fits = purrr::map(comparisons, "fit")),
    options = list(
      alternative = alternative,
      weights = weights,
      reference_level = reference_level,
      strata = strata
    ),
    data_characteristics = list(
      missing = nrow(data) - length(time),
      total = length(time),
      events = purrr::map_int(split(event, group), sum)
    ),
    classes = "censored_logrank_test"
  )
}

#' @export
tidy.censored_logrank_test <- function(x, ...) {
  x$results$tests
}

#' @export
print.censored_logrank_test <- function(x, ...) {
  test <- switch(
    x$options$weights,
    log_rank = "Log-rank test",
    peto_peto = "Peto-Peto test"
  )
  sides <- switch(
    x$options$alternative,
    two_sided = "two-sided",
    lesser = "one-sided, lesser",
    greater = "one-sided, greater"
  )
  details <- paste(
    c(if (length(x$options$strata) > 0) "stratified", sides),
    collapse = ", "
  )
  cli::cli_inform(
    "{test} ({details}), reference: {x$options$reference_level}"
  )
  report_missing_simple(x)
  invisible(x)
}

# The column name for SAS code, or a placeholder if `expr` isn't a column.
sas_column <- function(expr, placeholder) {
  if (rlang::is_symbol(expr)) {
    rlang::as_string(expr)
  } else {
    placeholder
  }
}
