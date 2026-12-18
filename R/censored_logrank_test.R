#' Log-Rank Test for Censored Outcomes
#'
#' Compares the survival of several groups with a log-rank test. This is a
#' wrapper around [survival::survdiff()] that takes a data frame and its
#' columns.
#'
#' The test compares all groups at once: with more than two groups, it tests whether
#' any of the groups differ. With two groups, it compares the second group with the
#' reference group (i.e., the first factor level), and one-sided tests can be
#' used. The number of groups counts only the groups with complete rows.
#'
#' As in \pkg{survival} (e.g. [survival::coxph()]), the reference group is the
#' first level of `group` (with complete rows). To use another reference group,
#' change the order of the levels, e.g. with [stats::relevel()].
#'
#' Only right-censored data are allowed.
#'
#' @param time One numeric column of `data` for the time to the event or to
#'  censoring, with non-negative, finite values. Uses
#'  <[`tidy-select`][tidyselect::language]> to specify the value.
#' @param event One column of `data` with whole numbers for the event status:
#'  0 for censored and 1 for an event. Uses
#'  <[`tidy-select`][tidyselect::language]> to specify the value. Only right
#'  censoring is allowed.
#' @param group One factor column of `data` for the contrast of choice. The first
#'  level is the reference group when there are two possible values. Uses
#'  <[`tidy-select`][tidyselect::language]> to specify the value.
#' @param data A data frame.
#' @param ... Not currently used.
#' @param strata Zero or more factor columns of `data` that
#'   define the strata, e.g. `c(STRAT1, STRAT2)`. Uses
#'   <[`tidy-select`][tidyselect::language]> to specify the values. The default
#'   `NULL` gives an unstratified test.
#' @param alternative The alternative hypothesis, one of the following. The
#'   one-sided alternatives can only be used with two groups.
#'   - `"two_sided"`: the two groups differ.
#'   - `"lesser"`: the second group has fewer events than expected (O - E < 0),
#'     i.e. a lower hazard than the reference group under proportional hazards.
#'   - `"greater"`: the second group has more events than expected (O - E > 0),
#'     i.e. a higher hazard than the reference group under proportional
#'     hazards.
#' @param weights The weights for the event times, one of:
#'   - `"log_rank"`: equal weights, the standard log-rank test
#'     (`survdiff(rho = 0)`, SAS `TEST=LOGRANK`).
#'   - `"peto_peto"`: weights by the Kaplan-Meier estimate of survival, which
#'     emphasizes early differences (`survdiff(rho = 1)`, SAS
#'     `TEST=FLEMING(1,0)`, not SAS `TEST=PETO`; see Details).
#'
#'   The weights decide which event times count most, so with non-proportional
#'   hazards the weighted and the unweighted test can lead to different
#'   conclusions.
#' @param na_rm A single logical. If `TRUE` (the default), rows with missing
#'   values in the `time`, `event`, `group`, or `strata` columns are removed,
#'   and their number is reported. Missing values in other columns of `data`
#'   don't matter. If `FALSE`, missing values in these columns are an error.
#'
#' @details
#' The test is computed by [survival::survdiff()]. [translate()] shows the R
#' code and the equivalent SAS code for `Proc Lifetest`.
#'
#' @includeRmd man/_rmd/censored_logrank_test.Rmd
#'
#' @return An object with classes `"censored_logrank_test"` and
#'   `"segue_object"` with elements
#'   - `code`: contains code in R and SAS for [translate()].
#'   - `results`: a list with one element, the [survival::survdiff()] result.
#'     Use [tidy()][tidy.censored_logrank_test()] to get the test results.
#'   - `data_characteristics`: characteristics of the data.
#'   - `options`: records options that were used by the function.
#' @seealso [tidy.censored_logrank_test()], [survival::Surv()],
#'   [survival::survdiff()]
#' @references
#' Harrington, D. P., and Fleming, T. R. 1982. "A Class of Rank Test
#' Procedures for Censored Survival Data." _Biometrika_ 69 (3): 553-566.
#' \doi{10.1093/biomet/69.3.553}.
#'
#' Mantel, N. 1966. "Evaluation of Survival Data and Two New Rank Order
#' Statistics Arising in Its Consideration." _Cancer Chemotherapy Reports_ 50
#' (3): 163-170.
#'
#' Peto, R., and Peto, J. 1972. "Asymptotically Efficient Rank Invariant Test
#' Procedures." _Journal of the Royal Statistical Society, Series A_ 135 (2):
#' 185-207. \doi{10.2307/2344317}.
#'
#' SAS Institute Inc. 2015. "The LIFETEST Procedure." In _SAS/STAT 14.1 User's
#' Guide_. SAS Institute Inc., Cary, NC.
#'
#' CAMIS Working Group. "R vs SAS: Weighted Log-Rank Tests."
#' \url{https://psiaims.github.io/CAMIS/Comp/r-sas\%20weighted\%20logrank.html}
#' @examples
#' if (rlang::is_installed(c("coin", "dplyr", "survival"))) {
#'   # `event` is logical in coin's glioma data, and must be 0 or 1.
#'   glioma <- coin::glioma |> dplyr::mutate(event = as.integer(event))
#'
#'   # Two groups: the chi-square statistic
#'   res <- censored_logrank_test(
#'     time,
#'     event = event,
#'     group = group,
#'     data = glioma
#'   )
#'   print(res)
#'   print(tidy(res))
#'
#'   # Two groups, stratified by histology
#'   res_strat <- censored_logrank_test(
#'     time,
#'     event = event,
#'     group = group,
#'     data = glioma,
#'     strata = histology
#'   )
#'   print(tidy(res_strat))
#'
#'   # A one-sided test uses the z statistic: does RIT have a lower hazard than
#'   # Control, the reference group?
#'   res_lesser <- censored_logrank_test(
#'     time,
#'     event = event,
#'     group = group,
#'     data = glioma,
#'     alternative = "lesser"
#'   )
#'   print(tidy(res_lesser))
#' }
#' @family Censored Survival Outcomes
#' @export
censored_logrank_test <- function(
  time,
  event,
  group,
  data,
  ...,
  strata = NULL,
  alternative = c("two_sided", "lesser", "greater"),
  weights = c("log_rank", "peto_peto"),
  na_rm = TRUE
) {
  rlang::check_installed("survival")
  rlang::check_dots_empty()
  rlang::check_data_frame(data)
  alternative <- rlang::arg_match(alternative)
  weights <- rlang::arg_match(weights)
  rho <- switch(weights, log_rank = 0, peto_peto = 1)
  rlang::check_bool(na_rm)

  time_col <- select_columns(rlang::enquo(time), data, "time")
  event_col <- select_columns(rlang::enquo(event), data, "event")
  group_col <- select_columns(rlang::enquo(group), data, "group")
  strata <- select_columns(
    rlang::enquo(strata),
    data,
    "strata",
    min = 0,
    max = Inf
  )
  check_time_column(data[[time_col]], time_col, "time")
  check_event_column(data[[event_col]], event_col, "event")
  check_factor_column(data[[group_col]], group_col, "group")
  for (col in strata) {
    check_factor_column(data[[col]], col, "strata")
  }

  # The reference group is chosen after missing values are removed.
  groups_in_data <- levels(factor(data[[group_col]]))

  # The analysis data has only the variables of the analysis, so that missing
  # values elsewhere in `data` don't remove rows.
  analysis <- data.frame(
    .time = data[[time_col]],
    .event = data[[event_col]],
    .group = data[[group_col]],
    data[strata],
    check.names = FALSE
  )
  if (!na_rm) {
    check_no_missing(analysis, c(time_col, event_col, group_col, strata))
  }
  analysis <- analysis[stats::complete.cases(analysis), , drop = FALSE]
  time <- analysis$.time
  event <- analysis$.event
  group <- factor(analysis$.group)

  dropped_groups <- setdiff(groups_in_data, levels(group))
  if (length(dropped_groups) > 0) {
    cli::cli_warn(
      "{cli::qty(dropped_groups)}The group{?s} {.val {dropped_groups}} {?has/have} no
       rows without missing values and {?is/are} left out of the analysis."
    )
  }
  if (nlevels(group) < 2) {
    cli::cli_abort(
      "{.arg group} must have at least two groups with complete data, not
       {nlevels(group)}."
    )
  }

  # With two groups, the test compares the second group with the reference group,
  # the first level, so it can be one-sided. With more groups, it tests whether
  # any of the groups differ.
  num_groups <- nlevels(group)
  reference_level <- NULL
  if (num_groups > 2) {
    if (alternative != "two_sided") {
      cli::cli_abort(
        "With {num_groups} groups, {.arg alternative} must be
         {.val two_sided}, not {.val {alternative}}."
      )
    }
  } else {
    reference_level <- levels(group)[1]
  }

  # ----------------------------------------------------------------------------
  # The R code is a template with the user's column names and `data` for the
  # data. The SAS code uses placeholders (`&time`, `&censor`, `&group`,
  # `&strata`), as the SAS code of censored_survival_table() does. The
  # evaluated call uses the columns in `analysis` instead.

  time_sym <- rlang::sym(time_col)
  event_sym <- rlang::sym(event_col)
  group_sym <- rlang::sym(group_col)

  rhs_expr <- group_sym
  rhs <- quote(.group)
  if (length(strata) > 0) {
    strata_term <- rlang::call2("strata", !!!rlang::syms(strata))
    rhs_expr <- rlang::expr(!!rhs_expr + !!strata_term)
    rhs <- rlang::expr(.group + !!strata_term)
  }
  formula_expr <- rlang::expr(Surv(!!time_sym, !!event_sym) ~ !!rhs_expr)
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

  # SAS code for Proc Lifetest. `(0)` gives the `event` value of censored rows.
  sas_test <- switch(weights, log_rank = "logrank", peto_peto = "fleming(1,0)")
  sas_strata <- c("&group", "/")
  if (length(strata) > 0) {
    sas_strata <- c("&strata", "/", "group=&group")
  }
  code_sas <- list(
    proc = "lifetest",
    time = "&time*&censor(0)",
    strata = c(sas_strata, paste0("test=", sas_test))
  )

  code_r <- rlang::call2(
    "survdiff",
    .ns = "survival",
    formula_expr,
    data = quote(data),
    rho = rho
  )
  # Hold back the warnings from `survdiff()` until we know whether the test can
  # be computed. If it can't, `survdiff()` warns about its NaN p-value, and we
  # give our own warning instead.
  survdiff_warnings <- list()
  fit <- withCallingHandlers(
    rlang::eval_bare(rlang::call2(
      "survdiff",
      .ns = "survival",
      formula,
      data = analysis,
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
  } else if (num_groups == 2) {
    other_group <- setdiff(levels(group), reference_level)
    cli::cli_warn(
      "The test of {.val {other_group}} vs. {.val {reference_level}} can't be
       computed: no events happened while both groups were at risk."
    )
  } else {
    cli::cli_warn(
      "The test can't be computed: no events happened while at least two groups
       were at risk."
    )
  }

  # ----------------------------------------------------------------------------

  new_segue(
    code = list(r = list(code_r), sas = list(code_sas)),
    results = list(fit),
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

#' Tidy the Results of a Log-Rank Test
#'
#' Turns the result of [censored_logrank_test()] into a tibble with one row,
#' with the same columns as [broom::tidy()] gives for tests from \pkg{stats}
#' (see [broom::tidy.htest()]), without the estimate and confidence interval.
#'
#' @param x An object from [censored_logrank_test()].
#' @param ... Not currently used.
#'
#' @return A tibble with one row and the columns:
#'   - `statistic`: for two-sided tests, the chi-square statistic of
#'     [survival::survdiff()], which SAS also reports. For one-sided tests, the
#'     z statistic: the observed minus the expected number of events (with
#'     weights, if any) in the second group, summed over the strata, divided by
#'     its standard deviation. A negative value means that the group had fewer
#'     events than expected, i.e. a lower hazard than the reference group.
#'   - `p.value`: the p-value for `alternative`.
#'   - `parameter` (only for two-sided tests): the degrees of freedom of the
#'     chi-square statistic: the number of groups with expected events, minus 1.
#'   - `method`: the name of the test, e.g. `"Stratified log-rank test"`.
#'   - `alternative`: the alternative hypothesis, with the values of
#'     \pkg{stats}: `"two.sided"`, `"less"`, or `"greater"`.
#'
#'   As with [broom::tidy()] for \pkg{stats} tests, `statistic` and `parameter`
#'   are named vectors (`"chi-squared"` or `"z"`, and `"df"`). If the test
#'   can't be computed because no events happened while at least two groups were
#'   at risk, `statistic`, `parameter`, and `p.value` are `NA`.
#' @seealso [censored_logrank_test()]
#' @examples
#' if (rlang::is_installed(c("coin", "dplyr", "survival"))) {
#'   glioma <- coin::glioma |> dplyr::mutate(event = as.integer(event))
#'
#'   # Two-sided: the chi-square statistic
#'   res <- censored_logrank_test(
#'     time,
#'     event = event,
#'     group = group,
#'     data = glioma
#'   )
#'   print(tidy(res))
#'
#'   # One-sided: the z statistic
#'   res_lesser <- censored_logrank_test(
#'     time,
#'     event = event,
#'     group = group,
#'     data = glioma,
#'     alternative = "lesser"
#'   )
#'   print(tidy(res_lesser))
#' }
#' @export
tidy.censored_logrank_test <- function(x, ...) {
  options <- x$options
  method <- logrank_label(options)
  # One-sided tests are only possible with two groups.
  if (options$alternative == "two_sided") {
    return(alt_tidy_survdiff(x$results[[1]], method))
  }
  broom::tidy(logrank_z_htest(x$results[[1]], options, method))
}

# The test can't be computed if no events happened while at least two groups
# were at risk: then all variances are 0. `survdiff()` can return rounding
# error instead of exactly 0 (e.g. 2.2e-16), so variances up to a small
# tolerance count as 0.
can_compute_logrank <- function(fit) {
  any(is_positive_variance(diag(as.matrix(fit$var))))
}

is_positive_variance <- function(x) {
  x > sqrt(.Machine$double.eps)
}

# The test of a `survdiff()` fit as an `htest` object, so that `broom::tidy()`
# gives the same columns as for other tests. This follows `print.survdiff()`:
# - With one group (the one-sample test against expected survival, from
#   `offset()` in the formula), the test is the z statistic
#   sign(E - O) * sqrt(chi-square), which is positive if fewer events happened
#   than expected. Its two-sided p-value is that of the chi-square statistic
#   with 1 degree of freedom, so the htest has no `parameter`.
# - With more groups, the test is the chi-square statistic, with the number of
#   groups with expected events, minus 1, as the degrees of freedom.
# Both tests are two-sided.
survdiff_htest <- function(fit, method) {
  one_group <- length(fit$n) == 1
  statistic <- NA_real_
  p_value <- NA_real_
  df <- NA_real_
  if (can_compute_logrank(fit)) {
    statistic <- fit$chisq
    df <- 1
    if (!one_group) {
      df <- sum(rowSums(as.matrix(fit$exp)) > 0) - 1
    }
    p_value <- stats::pchisq(statistic, df = df, lower.tail = FALSE)
  }
  test <- list(
    statistic = c("chi-squared" = statistic),
    parameter = c(df = df),
    p.value = p_value,
    method = method,
    alternative = "two.sided"
  )
  if (one_group) {
    z <- sign(sum(fit$exp) - sum(fit$obs)) * sqrt(statistic)
    test$statistic <- c(z = z)
    test$parameter <- NULL
  }
  structure(test, class = "htest")
}

# Unlike `broom::tidy()` for `survdiff` objects, which gives one row per group,
# this gives one row for the test, with the columns of `broom::tidy()` for
# `htest` objects.
alt_tidy_survdiff <- function(fit, method) {
  broom::tidy(survdiff_htest(fit, method))
}

# The one-sided test of a `survdiff()` fit of two groups: the second group
# against the reference group. It needs the direction, so it uses
# z = (O - E) / sqrt(V) of the second group, which is negative if it had fewer
# events than expected.
logrank_z_htest <- function(fit, options, method) {
  # `survdiff()` names the groups `.group=<level>`, after the column of the
  # analysis data.
  fit_groups <- sub("^\\.group=", "", names(fit$n))
  k <- which(fit_groups != options$reference_level)
  # With strata, `obs` and `exp` have one column per stratum.
  o_minus_e <- rowSums(as.matrix(fit$obs - fit$exp))[k]
  variance <- fit$var[k, k]

  z <- NA_real_
  if (is_positive_variance(variance)) {
    z <- unname(o_minus_e / sqrt(variance))
  }
  p_value <- switch(
    options$alternative,
    lesser = stats::pnorm(z),
    greater = stats::pnorm(z, lower.tail = FALSE)
  )
  structure(
    list(
      statistic = c(z = z),
      p.value = p_value,
      method = method,
      alternative = convert_alternative(options$alternative)
    ),
    class = "htest"
  )
}

logrank_label <- function(options) {
  stratified <- length(options$strata) > 0
  switch(
    options$weights,
    log_rank = if (stratified) "Stratified log-rank test" else "Log-rank test",
    peto_peto = if (stratified) {
      "Stratified Peto-Peto test"
    } else {
      "Peto-Peto test"
    }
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
  details <- sides
  if (length(x$options$strata) > 0) {
    details <- c("stratified", details)
  }
  details <- paste(details, collapse = ", ")
  reference <- ""
  if (!is.null(x$options$reference_level)) {
    reference <- paste0(", reference: ", x$options$reference_level)
  }
  # Everything goes to stdout: cli formats the text, and cat_line() writes it.
  cli::cat_line(
    c(
      cli::format_inline("{test} ({details}){reference}"),
      format_missing_simple(x)
    )
  )
  invisible(x)
}
