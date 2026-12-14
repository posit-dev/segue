#' Log-Rank Test for Censored Outcomes
#'
#' Compares the survival of treatment arms with a log-rank test. This is a
#' wrapper around [survival::survdiff()] that takes a data frame and its
#' columns.
#'
#' With two arms, both methods give the same test. With more than two arms,
#' `method = "pairwise"` compares each arm with the reference arm in a separate
#' test that uses only the rows of those two arms. The p-values are not
#' adjusted for multiple comparisons. `method = "global"` tests whether any of
#' the arms differ, in one test of all arms.
#'
#' @param data A data frame.
#' @param time <[`data-masking`][rlang::args_data_masking]> The time to the
#'   event or to censoring: non-negative, finite numbers.
#' @param event <[`data-masking`][rlang::args_data_masking]> The event status,
#'   with the codes of [survival::Surv()] for right-censored data: `TRUE` or 1
#'   for events and `FALSE` or 0 for censored observations, or 2 for events and
#'   1 for censored observations. See the section on ADaM data in Details.
#' @param group <[`data-masking`][rlang::args_data_masking]> The treatment
#'   arms: a factor or character vector.
#' @param ... Not currently used.
#' @param strata <[`tidy-select`][tidyselect::language]> Factor or character
#'   columns that define the strata, e.g. `c(STRAT1, STRAT2)`. The default
#'   `NULL` gives an unstratified test.
#' @param method How to compare more than two arms, one of:
#'   - `"pairwise"`: each arm against the reference arm, in a separate test of
#'     the rows of those two arms.
#'   - `"global"`: all arms in one test.
#' @param reference_level A single string: the level of `group` that the other
#'   arms are compared against. The default `NULL` uses the first level. Only
#'   for `method = "pairwise"`.
#' @param alternative The alternative hypothesis, one of:
#'   - `"two_sided"`: the arm and the reference arm differ.
#'   - `"lesser"`: the arm has fewer events than expected (O - E < 0), i.e. a
#'     lower hazard than the reference arm under proportional hazards.
#'   - `"greater"`: the arm has more events than expected (O - E > 0), i.e. a
#'     higher hazard than the reference arm under proportional hazards.
#' @param weights The weights for the event times, one of:
#'   - `"log_rank"`: equal weights, the standard log-rank test
#'     (`survdiff(rho = 0)`).
#'   - `"peto_peto"`: weights by the Kaplan-Meier estimate of survival, which
#'     emphasizes early differences (`survdiff(rho = 1)`). This is the
#'     Fleming-Harrington G(1, 0) test, i.e. SAS `TEST=FLEMING(1,0)` in
#'     `PROC LIFETEST`, *not* SAS `TEST=PETO`.
#'
#'   The weights decide which event times count most, so with non-proportional
#'   hazards the weighted and the unweighted test can lead to different
#'   conclusions.
#' @param na_rm A single logical. If `TRUE` (the default), rows with missing
#'   values in `time`, `event`, `group`, or `strata` are removed, and their
#'   number is reported. Missing values in other columns of `data` don't
#'   matter. If `FALSE`, missing values in these variables are an error.
#'
#' @details
#' ## ADaM data
#'
#' ADaM's censoring variable `CNSR` has the opposite coding of `event`: 0 for
#' events and positive values for censored observations, with one code per
#' reason for censoring. Use `event = CNSR == 0` rather than `event = CNSR`.
#'
#' @return An object with classes `"censored_logrank_test"` and
#'   `"segue_object"` with elements
#'   - `code`: contains code in R and SAS for [translate()].
#'   - `results`: a list with the [survival::survdiff()] result of each
#'     comparison. [tidy()] turns them into a tibble with one row per
#'     comparison and the columns:
#'     - `group`: the arm that is compared with the reference arm.
#'     - `reference_level`: the reference arm.
#'     - `o_minus_e`: the observed minus the expected number of events (with
#'       weights, if any) in the arm `group`, summed over the strata.
#'     - `variance`: the variance of `o_minus_e`.
#'     - `statistic`: the z statistic, `o_minus_e / sqrt(variance)`.
#'     - `p.value`: the p-value for `alternative`.
#'
#'     `o_minus_e` and `statistic` are for the arm `group`, not for the
#'     reference arm. A negative value means that the arm had fewer events than
#'     expected, i.e. a lower hazard than the reference arm, which is the
#'     direction that `alternative = "lesser"` tests.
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
  method = c("pairwise", "global"),
  reference_level = NULL,
  alternative = c("two_sided", "lesser", "greater"),
  weights = c("log_rank", "peto_peto"),
  na_rm = TRUE
) {
  rlang::check_installed("survival")
  # Capture the expressions before the arguments are evaluated.
  time_quo <- rlang::enquo(time)
  event_quo <- rlang::enquo(event)
  group_quo <- rlang::enquo(group)
  strata_quo <- rlang::enquo(strata)

  rlang::check_dots_empty()
  rlang::check_data_frame(data)
  method <- rlang::arg_match(method)
  alternative <- rlang::arg_match(alternative)
  if (method == "global" && alternative != "two_sided") {
    cli::cli_abort(
      "{.code method = \"global\"} needs {.code alternative = \"two_sided\"},
       not {.val {alternative}}."
    )
  }
  if (method == "global" && !is.null(reference_level)) {
    cli::cli_abort(
      "{.arg reference_level} can't be used with {.code method = \"global\"},
       which tests all arms at once."
    )
  }
  weights <- rlang::arg_match(weights)
  rho <- switch(weights, log_rank = 0, peto_peto = 1)
  rlang::check_bool(na_rm)

  # What the user wrote, e.g. `AVAL` or `CNSR == 0`, for error messages.
  labels <- purrr::map_chr(
    list(time = time_quo, event = event_quo, group = group_quo),
    rlang::as_label
  )

  time <- rlang::eval_tidy(time_quo, data)
  check_time(time, labels[["time"]])
  check_one_per_row(time, nrow(data), labels[["time"]])
  event <- rlang::eval_tidy(event_quo, data)
  check_event(event, labels[["event"]])
  check_one_per_row(event, nrow(data), labels[["event"]])
  group <- rlang::eval_tidy(group_quo, data)
  check_grouping(group, labels[["group"]])
  check_one_per_row(group, nrow(data), labels[["group"]])
  strata <- names(tidyselect::eval_select(strata_quo, data))
  for (col in strata) {
    check_grouping(data[[col]], col, arg = "strata")
  }

  # SAS needs the value of `event` for censored observations: 1 with the codes
  # 1 and 2, as in `Surv()`, and 0 otherwise.
  sas_censor_value <- if (any(event == 2, na.rm = TRUE)) 1 else 0
  # `Surv()` turns the codes into 0 (censored) and 1 (event), and invalid codes
  # into `NA`, which are then handled as missing values.
  event <- survival::Surv(time, event)[, "status"]

  # The reference arm comes from the arms in the data, so that missing values
  # can't change it.
  arms_in_data <- levels(factor(group))
  if (method == "pairwise") {
    reference_level <- check_level(reference_level, factor(group))
  }

  # The analysis data has only the variables of the analysis, so that missing
  # values elsewhere in `data` don't remove rows.
  analysis <- data.frame(
    .time = time,
    .event = event,
    .group = group,
    data[strata],
    check.names = FALSE
  )
  if (!na_rm) {
    check_no_missing(analysis, c(labels, strata))
  }
  analysis <- analysis[stats::complete.cases(analysis), , drop = FALSE]
  time <- analysis$.time
  event <- analysis$.event
  group <- factor(analysis$.group)

  dropped_arms <- setdiff(arms_in_data, levels(group))
  if (!is.null(reference_level) && reference_level %in% dropped_arms) {
    cli::cli_abort(
      "The reference arm {.val {reference_level}} has no rows without missing
       values."
    )
  }
  if (length(dropped_arms) > 0) {
    cli::cli_warn(
      "{cli::qty(dropped_arms)}The arm{?s} {.val {dropped_arms}} {?has/have} no
       rows without missing values and {?is/are} left out of the analysis."
    )
  }
  if (nlevels(group) < 2) {
    cli::cli_abort(
      "{.arg group} must have at least two groups with complete data, not
       {nlevels(group)}."
    )
  }

  # ----------------------------------------------------------------------------
  # The R and SAS code are templates: they show the user's expressions, and
  # placeholders for the data (`data` in R, `&dsn` in SAS). The evaluated call
  # uses the columns in `analysis` instead, so that the expressions aren't
  # evaluated again, outside of the data mask (where e.g. the `.data` pronoun
  # doesn't exist).

  time_expr <- rlang::quo_get_expr(time_quo)
  event_expr <- rlang::quo_get_expr(event_quo)
  group_expr <- rlang::quo_get_expr(group_quo)

  rhs_expr <- group_expr
  rhs <- quote(.group)
  if (length(strata) > 0) {
    strata_term <- rlang::call2("strata", !!!rlang::syms(strata))
    rhs_expr <- rlang::expr(!!rhs_expr + !!strata_term)
    rhs <- rlang::expr(.group + !!strata_term)
  }
  formula_expr <- rlang::expr(Surv(!!time_expr, !!event_expr) ~ !!rhs_expr)
  formula_env <- rlang::env(
    rlang::base_env(),
    Surv = survival::Surv,
    strata = survival::strata
  )
  formula <- rlang::new_formula(
    quote(Surv(.time, .event)),
    rhs,
    env = formula_env
  )

  # SAS code for PROC LIFETEST. Expressions that aren't a single column get a
  # placeholder, such as `&time`.
  sas_group <- sas_column(group_expr, "&group")
  sas_censor <- if (rlang::is_symbol(event_expr)) {
    paste0(rlang::as_string(event_expr), "(", sas_censor_value, ")")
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
    data = "&dsn",
    time = paste0(
      sas_column(time_expr, "&time"),
      "*",
      sas_censor
    ),
    strata = c(sas_strata, paste0("test=", sas_test))
  )

  # Each test compares the arms in `arms`: two arms per test for
  # `method = "pairwise"` (the reference arm and one other arm), all arms for
  # `method = "global"`. A test of some of the arms uses only their rows.
  fit_arms <- function(arms) {
    subset_expr <- NULL
    subset <- NULL
    if (length(arms) < nlevels(group)) {
      arms_call <- rlang::call2("c", !!!arms)
      subset_expr <- list(subset = rlang::expr(!!group_expr %in% !!arms_call))
      subset <- list(subset = rlang::expr(.group %in% !!arms_call))
      code_sas$where <- paste0(
        sas_group,
        " in (",
        paste0("\"", arms, "\"", collapse = ", "),
        ")"
      )
    }
    code_r <- rlang::call2(
      "survdiff",
      .ns = "survival",
      formula_expr,
      data = quote(data),
      !!!subset_expr,
      rho = rho
    )
    # Hold back the warnings from `survdiff()` until we know whether the test
    # can be computed. If it can't, `survdiff()` warns about its NaN p-value,
    # and we give our own warning instead.
    survdiff_warnings <- list()
    fit <- withCallingHandlers(
      rlang::eval_bare(rlang::call2(
        "survdiff",
        .ns = "survival",
        formula,
        data = analysis,
        !!!subset,
        rho = rho
      )),
      warning = function(cnd) {
        survdiff_warnings <<- c(survdiff_warnings, list(cnd))
        invokeRestart("muffleWarning")
      }
    )
    fit$call <- code_r

    if (can_compute_logrank(fit)) {
      purrr::walk(survdiff_warnings, warning)
    } else if (length(arms) == 2) {
      cli::cli_warn(
        "The test of {.val {arms[2]}} vs. {.val {arms[1]}} can't be computed:
         no events happened while both arms were at risk."
      )
    } else {
      cli::cli_warn(
        "The global test can't be computed: no events happened while at least
         two arms were at risk."
      )
    }
    list(fit = fit, code_r = code_r, code_sas = code_sas)
  }
  tested_arms <- switch(
    method,
    pairwise = purrr::map(
      setdiff(levels(group), reference_level),
      \(arm) c(reference_level, arm)
    ),
    global = list(levels(group))
  )
  comparisons <- purrr::map(tested_arms, fit_arms)

  # ----------------------------------------------------------------------------

  new_segue(
    code = list(
      r = purrr::map(comparisons, "code_r"),
      sas = purrr::map(comparisons, "code_sas")
    ),
    results = purrr::map(comparisons, "fit"),
    options = list(
      method = method,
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
  if (x$options$method == "global") {
    return(logrank_global_row(x$results[[1]]))
  }
  reference_level <- x$options$reference_level
  tests <- purrr::map(x$results, \(fit) logrank_test_row(fit, reference_level))
  tests <- purrr::list_rbind(tests)
  tests$statistic <- tests$o_minus_e / sqrt(tests$variance)
  tests$statistic[tests$variance == 0] <- NA
  tests$p.value <- switch(
    x$options$alternative,
    two_sided = 2 * stats::pnorm(-abs(tests$statistic)),
    lesser = stats::pnorm(tests$statistic),
    greater = stats::pnorm(tests$statistic, lower.tail = FALSE)
  )
  tests
}

# The test can't be computed if no events happened while at least two arms
# were at risk: then all variances are 0.
can_compute_logrank <- function(fit) {
  any(diag(as.matrix(fit$var)) > 0)
}

# The chi-square test of a `survdiff()` fit of all arms, with the degrees of
# freedom of `print.survdiff()`: the number of arms with expected events,
# minus 1.
logrank_global_row <- function(fit) {
  if (!can_compute_logrank(fit)) {
    return(tibble::tibble(
      statistic = NA_real_,
      parameter = NA_real_,
      p.value = NA_real_
    ))
  }
  tibble::tibble(
    statistic = fit$chisq,
    parameter = sum(rowSums(as.matrix(fit$exp)) > 0) - 1,
    p.value = fit$pvalue
  )
}

# O - E and its variance for the arm that a `survdiff()` fit of two arms
# compares with the reference arm. With strata, `obs` and `exp` have one column
# per stratum.
logrank_test_row <- function(fit, reference_level) {
  # `survdiff()` names the arms `.group=<level>`, after the column of the
  # analysis data.
  arms <- sub("^\\.group=", "", names(fit$n))
  k <- which(arms != reference_level)
  tibble::tibble(
    group = arms[k],
    reference_level = reference_level,
    o_minus_e = rowSums(as.matrix(fit$obs - fit$exp))[k],
    variance = fit$var[k, k]
  )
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
    c(
      if (x$options$method == "global") "global",
      if (length(x$options$strata) > 0) "stratified",
      sides
    ),
    collapse = ", "
  )
  reference <- if (x$options$method == "pairwise") {
    paste0(", reference: ", x$options$reference_level)
  }
  cli::cli_inform("{test} ({details}){reference}")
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
