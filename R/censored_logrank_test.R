#' Log-Rank Test for Censored Outcomes
#'
#' Compares the survival of treatment arms with a log-rank test. This is a
#' wrapper around [survival::survdiff()] that takes a data frame and its
#' columns.
#'
#' With more than two arms, the default `method = "global"` tests whether any
#' of the arms differ, in one test of all arms. `method = "pairwise"` compares
#' each arm with the reference arm in a separate test that uses only the rows of
#' those two arms. The p-values are not adjusted for multiple comparisons.
#'
#' With two arms, both methods give the same test of the arm against the
#' reference arm, so the method is always `"global"`, and one-sided tests and
#' `reference_level` can be used with it. The number of arms counts only the
#' arms with complete rows.
#'
#' Only right-censored data are allowed.
#'
#' @param time One numeric column of `data` for the time to the event or to
#'  censoring, with non-negative, finite values. Uses
#'  <[`tidy-select`][tidyselect::language]> to specify the value.
#' @param event One column of `data` with whole numbers for the event status:
#'  0 for censored and 1 for an event. Uses
#'  <[`tidy-select`][tidyselect::language]> to specify the value.
#' @param group One factor column of `data` for the treatment arms. The order
#'  of the levels sets the default reference arm. Uses <[`tidy-select`][tidyselect::language]> to specify the value.
#' @param data A data frame.
#' @param ... Not currently used.
#' @param strata Zero or more factor columns of `data` that
#'   define the strata, e.g. `c(STRAT1, STRAT2)`. Uses
#'   <[`tidy-select`][tidyselect::language]> to specify the values. The default
#'   `NULL` gives an unstratified test.
#' @param method How to compare more than two arms (with two arms, it is always
#'   `"global"`), one of:
#'   - `"global"` (the default): all arms in one test.
#'   - `"pairwise"`: each arm against the reference arm, in a separate test of
#'     the rows of those two arms.
#' @param reference_level A single string: the level of `group` that the other
#'   arms are compared against. The default `NULL` uses the first level of
#'   `group` with complete rows. With more than two arms, only for
#'   `method = "pairwise"`.
#' @param alternative The alternative hypothesis, one of the following. With
#'   more than two arms, the one-sided alternatives need
#'   `method = "pairwise"`.
#'   - `"two_sided"`: the arm and the reference arm differ.
#'   - `"lesser"`: the arm has fewer events than expected (O - E < 0), i.e. a
#'     lower hazard than the reference arm under proportional hazards.
#'   - `"greater"`: the arm has more events than expected (O - E > 0), i.e. a
#'     higher hazard than the reference arm under proportional hazards.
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
#'   - `results`: a list with the [survival::survdiff()] result of each test.
#'     [tidy()] turns them into a tibble with one row per test and the
#'     columns:
#'     - `group1`, `group2` (not for the global test of more than two arms):
#'       the arm and the reference arm it is compared with.
#'     - `o_minus_e` (not for the global test of more than two arms): the
#'       observed minus the expected number of events (with weights, if any) in
#'       the arm `group1`, summed over the strata. A negative value means that
#'       the arm had fewer events than expected, i.e. a lower hazard than the
#'       reference arm.
#'     - `variance` (not for the global test of more than two arms): the
#'       variance of `o_minus_e`.
#'     - `statistic`: for two-sided tests, the chi-square statistic of
#'       [survival::survdiff()], which SAS also reports. For one-sided tests,
#'       the z statistic `o_minus_e / sqrt(variance)`, which keeps the
#'       direction that `alternative` tests.
#'     - `parameter` (only for two-sided tests): the degrees of freedom of the
#'       chi-square statistic.
#'     - `p.value`: the p-value for `alternative`.
#'     - `method`: the name of the test, e.g. `"Stratified log-rank test"`.
#'     - `alternative`: the alternative hypothesis.
#'   - `data_characteristics`: characteristics of the data.
#'   - `options`: records options that were used by the function.
#' @seealso [survival::Surv()], [survival::survdiff()]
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
#' @export
censored_logrank_test <- function(
  time,
  event,
  group,
  data,
  ...,
  strata = NULL,
  method = c("global", "pairwise"),
  reference_level = NULL,
  alternative = c("two_sided", "lesser", "greater"),
  weights = c("log_rank", "peto_peto"),
  na_rm = TRUE
) {
  rlang::check_installed("survival")
  rlang::check_dots_empty()
  rlang::check_data_frame(data)
  method <- rlang::arg_match(method)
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

  # A given reference arm must be one of the arms in the data. The default
  # reference arm is chosen after missing values are removed.
  arms_in_data <- levels(factor(data[[group_col]]))
  if (!is.null(reference_level)) {
    reference_level <- check_level(reference_level, factor(data[[group_col]]))
  }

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

  # With two arms, the global test is the test of the arm against the reference
  # arm, so the method doesn't matter: it is always "global", and one-sided
  # tests and `reference_level` work. With more arms, they need pairwise tests.
  num_arms <- nlevels(group)
  if (num_arms == 2) {
    method <- "global"
  }
  if (method == "global" && num_arms > 2) {
    if (alternative != "two_sided") {
      cli::cli_abort(
        c(
          "{.code method = \"global\"} with {num_arms} arms needs
           {.code alternative = \"two_sided\"}, not {.val {alternative}}.",
          "i" = "Use {.code method = \"pairwise\"} for one-sided tests."
        )
      )
    }
    if (!is.null(reference_level)) {
      cli::cli_abort(
        c(
          "{.arg reference_level} can't be used with
           {.code method = \"global\"} and {num_arms} arms, which tests all
           arms at once.",
          "i" = "Use {.code method = \"pairwise\"} to compare each arm with
                 {.arg reference_level}."
        )
      )
    }
  } else if (is.null(reference_level)) {
    reference_level <- levels(group)[1]
  }

  # ----------------------------------------------------------------------------
  # The R and SAS code are templates with the user's column names and
  # placeholders for the data (`data` in R, `&dsn` in SAS). The evaluated call
  # uses the columns in `analysis` instead.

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
  sas_strata <- c(group_col, "/")
  if (length(strata) > 0) {
    sas_strata <- c(strata, "/", paste0("group=", group_col))
  }
  code_sas <- list(
    proc = "lifetest",
    data = "&dsn",
    time = paste0(time_col, "*", event_col, "(0)"),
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
      subset_expr <- list(subset = rlang::expr(!!group_sym %in% !!arms_call))
      subset <- list(subset = rlang::expr(.group %in% !!arms_call))
      code_sas$where <- paste0(
        group_col,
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
  options <- x$options
  # Only the global test of more than two arms has no reference arm.
  if (is.null(options$reference_level)) {
    return(alt_tidy_survdiff(x$results[[1]], logrank_label(options)))
  }
  tests <- purrr::map(x$results, \(fit) logrank_pairwise_test(fit, options))
  purrr::list_rbind(tests)
}

# The test can't be computed if no events happened while at least two arms
# were at risk: then all variances are 0.
can_compute_logrank <- function(fit) {
  any(diag(as.matrix(fit$var)) > 0)
}

# The chi-square test of a `survdiff()` fit, as `survdiff()` and SAS report it,
# with the degrees of freedom of `print.survdiff()`: the number of arms with
# expected events, minus 1. Unlike `broom::tidy()` for `survdiff` objects, which
# gives one row per arm, this gives one row for the test. `method` is the name
# of the test; the chi-square test is always two-sided.
alt_tidy_survdiff <- function(fit, method) {
  statistic <- NA_real_
  parameter <- NA_real_
  p_value <- NA_real_
  if (can_compute_logrank(fit)) {
    statistic <- fit$chisq
    parameter <- sum(rowSums(as.matrix(fit$exp)) > 0) - 1
    p_value <- fit$pvalue
  }
  tibble::tibble(
    statistic = statistic,
    parameter = parameter,
    p.value = p_value,
    method = method,
    alternative = "two_sided"
  )
}

# The test of a `survdiff()` fit of two arms: the arm (`group1`) against the
# reference arm (`group2`). Two-sided tests use the chi-square statistic.
# One-sided tests need the direction, so they use z = (O - E) / sqrt(V) of the
# arm, which is negative if the arm had fewer events than expected.
logrank_pairwise_test <- function(fit, options) {
  # `survdiff()` names the arms `.group=<level>`, after the column of the
  # analysis data.
  arms <- sub("^\\.group=", "", names(fit$n))
  k <- which(arms != options$reference_level)
  # With strata, `obs` and `exp` have one column per stratum.
  o_minus_e <- rowSums(as.matrix(fit$obs - fit$exp))[k]
  variance <- fit$var[k, k]

  if (options$alternative == "two_sided") {
    test <- alt_tidy_survdiff(fit, logrank_label(options))
  } else {
    z <- if (variance > 0) o_minus_e / sqrt(variance) else NA_real_
    p_value <- switch(
      options$alternative,
      lesser = stats::pnorm(z),
      greater = stats::pnorm(z, lower.tail = FALSE)
    )
    test <- tibble::tibble(
      statistic = z,
      p.value = p_value,
      method = logrank_label(options),
      alternative = options$alternative
    )
  }
  tibble::tibble(
    group1 = arms[k],
    group2 = options$reference_level,
    o_minus_e = o_minus_e,
    variance = variance,
    test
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
  if (x$options$method == "global") {
    details <- c("global", details)
  }
  details <- paste(details, collapse = ", ")
  reference <- ""
  if (!is.null(x$options$reference_level)) {
    reference <- paste0(", reference: ", x$options$reference_level)
  }
  cli::cli_inform("{test} ({details}){reference}")
  report_missing_simple(x)
  invisible(x)
}
