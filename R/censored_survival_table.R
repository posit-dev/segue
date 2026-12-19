#' Create Life Tables with Survival Estimates
#'
#' [censored_survival_table()] creates nonparametric estimates of the survival
#' probability and cumulative hazard: Kaplan-Meier estimates for right-censored
#' data and Turnbull estimates for left- and interval-censored data.
#'
#' @family Censored Survival Outcomes
#' @param time One or two numeric columns of `data` for the event times, with
#'  non-negative, finite values. Uses <[`tidy-select`][tidyselect::language]>
#'  to specify the values. Use one column for right- or left-censored data (or
#'  data without censoring) and two columns, the lower and upper times, for
#'  interval-censored data.
#' @param event One column of `data` with whole numbers for the event status.
#'  Uses <[`tidy-select`][tidyselect::language]> to specify the value. The
#'  codes depend on `type`; see Details.
#' @param group Zero or more factor columns of `data` for the
#'  groups. Uses <[`tidy-select`][tidyselect::language]> to specify the values.
#'  The default, `NULL`, uses no groups.
#' @param data A data frame.
#' @param ... Named options to pass to [survival::survfit()]. See the
#'   "Options for `survfit()`" section in Details.
#' @param type A single character string for the type of censoring, passed to
#'   the `type` argument of [survival::Surv()]: `"right"`, `"left"`, or
#'   `"interval"`. The default, `NULL`, uses `"right"` for one `time` column
#'   and `"interval"` for two. `"left"` must be given explicitly because one
#'   column of times cannot show whether the data are left or right censored.
#' @param method A single character string with possible values:
#'   - `"survival"`: Uses defaults of [survival::survfit()]
#'   - `"survival_sas"`: Uses options with [survival::survfit()] to emulate the
#'      defaults used by \pkg{SAS}.
#' @param na_rm A single logical. If `TRUE` (the default), rows with missing
#'   values that are needed for the analysis are removed, and their number is
#'   reported (see "Missing values" in Details). If `FALSE`, these missing
#'   values are an error.
#'
#' @details
#'
#' \pkg{R}'s \pkg{survival} package has good concordance with what
#' `Proc Lifetest` and `Proc Iclifetest` produce (with the right options).
#' The two primary differences are:
#'
#' - The choice of transformation used to compute confidence intervals for
#'   survival probabilities. \pkg{survival} uses a log transformation while the
#'   \pkg{SAS} procedures use a log-log transformation.
#' - For ties, \pkg{survival} merges times that differ only by floating-point
#'   round-off, while \pkg{SAS} treats them as distinct times, so the risk sets
#'   can differ.
#'
#' The first point can be solved by providing a different value to the
#' `conf.type` argument. The second point can be solved by pre-rounding the
#' times to a standard level of precision (e.g., 6 or so decimal places).
#'
#' Using `method = "survival"` will use the R defaults, and
#' `method = "survival_sas"` has argument values that align with \pkg{SAS}.
#'
#' ## Censoring types and event codes
#'
#' The `event` codes follow [survival::Surv()]:
#'
#' - `type = "right"`: 0 for censored and 1 for an event. Codes of 1 and 2 are
#'   also allowed, with 1 for censored and 2 for an event.
#' - `type = "left"`: 0 for left censored (the event happened before the time)
#'   and 1 for an event.
#' - `type = "interval"`: 0 for right censored at the lower time, 1 for an
#'   event at the lower time, 2 for left censored at the lower time, and 3 for
#'   interval censored between the lower and upper times.
#'
#' For data without censoring, use `type = "right"` (which is the default) and
#' code every row as an event.
#'
#' ## Missing values
#'
#' With `na_rm = TRUE`, a row is removed when a value that [survival::Surv()]
#' needs is missing, or when a `group` value is missing. With interval censoring, the upper time is
#' used only for rows with an `event` value of 3 (interval censored), so it can
#' be missing for the other rows.
#'
#' @includeRmd man/_rmd/censored_survival_table.Rmd
#'
#' @details
#' ## Options for `survfit()`
#'
#' Named options in `...` are passed to [survival::survfit()], such as
#' `conf.int`, `conf.type`, `se.fit`, `stype`, `ctype`, `conf.lower`,
#' `start.time`, and `timefix`. `formula`, `data`, `subset`, `na.action`, and
#' the arguments that name columns (`weights`, `id`, `cluster`, `istate`, and
#' `etype`) are not allowed.
#'
#' With `method = "survival_sas"`, the options must give the same results as
#' the SAS code. If they are given, `conf.type` must be `"log-log"`, `timefix`
#' must be `FALSE`, `stype` must be `1`, and `conf.lower` must be `"usual"`.
#' `start.time` cannot be used.
#'
#' @return A [segue object][segue_object] with classes
#' `"censored_survival_table"` and `"segue_object"`. `results` is a list with
#' one element, the [survival::survfit()] result. `data_characteristics` has
#' these elements:
#'   - `missing`: The number of rows removed because of missing values.
#'   - `total`: The number of rows used in the analysis.
#'   - `censored`: The number of censored rows.
#'
#' `ptype` is a data frame with no rows and the time, event, and group columns
#' of `data`, which [tidy()] uses to give the group columns their types.
#'
#' @seealso [survival::Surv()], [survival::survfit()]
#' @references
#' Bland, J. M., & Altman, D. G. (1998). Survival probabilities (the
#' Kaplan-Meier method). _BMJ_, 317(7172), 1572-1580.
#'
#' Collett, D. (2023). "Modelling survival data in medical research_. Chapman
#' and Hall/CRC. \doi{10.1201/9781003282525}.
#'
#' Turnbull, B. W., & Mitchell, T. J. (1984). Nonparametric estimation of the
#' distribution of time to onset for specific diseases in survival/sacrifice
#' experiments. _Biometrics_, 41-50.
#'
#' Therneau, T. 2026. A package for survival analysis in \pkg{R}. \pkg{R}
#' package version 	3.8-12,
#' \url{https://cran.r-project.org/web/packages/survival/vignettes/survival.pdf}
#'
#' Atkinson, B. 2025 _SAS comparisons_
#' \url{https://bethatkinson.github.io/survivalVignettes/vignettes/sascomparisons.html}
#'
#' CAMIS Working Group page on the Kaplan-Meier method: \url{https://psiaims.github.io/CAMIS/Comp/r-sas_survival.html}
#'
#' @export
censored_survival_table <- function(
  time,
  event,
  group = NULL,
  data,
  ...,
  type = NULL,
  method = c("survival", "survival_sas"),
  na_rm = TRUE
) {
  rlang::check_installed("survival")
  rlang::check_data_frame(data)
  rlang::check_bool(na_rm)
  method <- rlang::arg_match(method, c("survival", "survival_sas"))
  the_dots <- list(...)
  check_survfit_dots(the_dots, method)

  times_cols <- select_columns(
    rlang::enquo(time),
    data,
    "time",
    min = 1,
    max = 2
  )
  event_col <- select_columns(rlang::enquo(event), data, "event")
  group_cols <- select_columns(
    rlang::enquo(group),
    data,
    "group",
    min = 0,
    max = Inf
  )

  type <- check_surv_type(type, times_cols)
  for (col in times_cols) {
    check_time_column(data[[col]], col, "time")
  }
  check_whole_number_column(data[[event_col]], event_col, "event")
  for (col in group_cols) {
    check_factor_column(data[[col]], col, "group")
  }

  # ----------------------------------------------------------------------------
  # Subset data

  opts <- list(
    method = method,
    time = times_cols,
    event = event_col,
    group = group_cols,
    type = type
  )

  mod_form <- surv_fit_formula(times_cols, event_col, group_cols, type)

  # survival::Surv() decides which rows are missing: a missing `time2` matters
  # only for interval-censored rows (status 3). Rows with missing groups are
  # also removed.
  data <- data[, c(times_cols, event_col, group_cols), drop = FALSE]
  if (!na_rm) {
    needed <- as.list(data[c(times_cols[1], event_col, group_cols)])
    if (length(times_cols) == 2) {
      upper <- data[[times_cols[2]]]
      needed[[times_cols[2]]] <- upper[data[[event_col]] %in% 3]
    }
    check_no_missing(needed, names(needed))
  }
  surv_obj <- rlang::eval_tidy(mod_form[[2]], data = data)
  complt_rows <- !is.na(surv_obj) &
    rowSums(is.na(data[, group_cols, drop = FALSE])) == 0
  data <- data[complt_rows, , drop = FALSE]
  surv_status <- unclass(surv_obj)[complt_rows, "status"]

  # ------------------------------------------------------------------------------
  # Process arguments

  # Argument names and values used by the survival functions
  cl <- rlang::call2(
    .ns = "survival",
    .fn = "survfit",
    formula = mod_form,
    data = quote(data),
    !!!the_dots
  )
  call_opts <- list()
  if (method == "survival_sas") {
    call_opts <- survfit_sas_options
  }

  cl <- rlang::call_modify(cl, !!!call_opts)
  res <- rlang::eval_tidy(cl)

  # ------------------------------------------------------------------------------
  # Call info

  survfit_opts <- the_dots
  survfit_opts[names(call_opts)] <- call_opts
  sas_code <- censored_survival_sas_code(survfit_opts, opts)

  # ------------------------------------------------------------------------------
  # Data Characteristics

  # Surv() codes events as 1 for all types; the other codes are censoring.
  data_summary <- list(
    missing = sum(!complt_rows),
    total = nrow(data),
    censored = sum(surv_status != 1)
  )

  # ----------------------------------------------------------------------------
  # Return

  res <- new_segue(
    code = list(r = list(cl), sas = list(sas_code)),
    options = opts,
    results = list(res),
    data_characteristics = data_summary,
    ptype = data,
    classes = "censored_survival_table"
  )
  res
}

# ------------------------------------------------------------------------------
# S3 methods

#' @export
print.censored_survival_table <- function(x, ...) {
  # Everything goes to stdout: cli formats the text, and cat_line() writes it.
  num_samples <- x$data_characteristics$total
  num_censored <- x$data_characteristics$censored
  data_bullets <- cli::format_bullets_raw(
    c(
      i = cli::format_inline("{num_samples} sample{?s}"),
      i = cli::format_inline("{num_censored} censored sample{?s}")
    )
  )
  title <- "Kaplan-Meier Curves"
  if (x$options$type %in% c("left", "interval")) {
    title <- "Turnbull Curves"
  }
  cli::cat_line(
    c(
      title,
      "",
      format_missing_simple(x),
      "Data:",
      data_bullets,
      "",
      cli::rule("Results"),
      ""
    )
  )

  rlang::check_installed("survival")
  print(x$results[[1]])

  invisible(x)
}

#' @export
tidy.censored_survival_table <- function(x, ...) {
  res <- broom::tidy(x$results[[1]], ...)
  if (any(names(res) == "strata")) {
    res <- strata_to_columns(
      res,
      ptype = x$ptype,
      group = x$options$group
    )
  }
  res
}

# ------------------------------------------------------------------------------
# Helpers

# Returns the censoring type. The default is "right" for one `time` column
# and "interval" for two.
# ------------------------------------------------------------------------------
# Check the arguments passed in `...` to survival::survfit().
#
# The allowed names are the arguments of survfit.formula() and those it passes
# on to survfitKM() and survfitTurnbull(), minus the ones that
# censored_survival_table() controls. The function makes `formula` and `data`
# and handles missing values itself (so `subset` and `na.action` are out).
# The arguments that name columns (`weights`, `id`, `cluster`, `istate`,
# `etype`) are out because `data` is reduced to the selected columns. `type` is
# an argument of censored_survival_table() so it cannot reach `...`.
#
# With `method = "survival_sas"`, the options must give the same results as
# the SAS code. The values in `survfit_sas_options` are needed to match SAS and
# are added to the survfit() call. The values in `survfit_sas_defaults` are the
# survfit() defaults, and other values change the estimates in ways that the
# SAS code does not reproduce (`stype = 2` is the Fleming-Harrington estimate
# and `conf.lower` changes the lower confidence limits). `start.time` drops
# the earlier times and has no SAS equivalent. Other values for these are
# errors. `conf.type` and `conf.int` are also used to write the SAS code, so
# their values are checked for both methods.

survfit_sas_options <- list(conf.type = "log-log", timefix = FALSE)

survfit_sas_defaults <- list(stype = 1, conf.lower = "usual")

survfit_sas_unsupported <- "start.time"

survfit_dots_allowed <- c(
  "stype",
  "ctype",
  "robust",
  "timefix",
  "model",
  "error",
  "entry",
  "time0",
  "se.fit",
  "conf.int",
  "conf.type",
  "conf.lower",
  "start.time",
  "influence"
)

survfit_dots_controlled <- c(
  "formula",
  "data",
  "subset",
  "na.action",
  "weights",
  "id",
  "cluster",
  "istate",
  "etype"
)

check_survfit_dots <- function(dots, method, call = rlang::caller_env()) {
  if (length(dots) == 0) {
    return(invisible(NULL))
  }
  dot_names <- rlang::names2(dots)
  if (any(dot_names == "")) {
    cli::cli_abort(
      "All arguments in {.arg ...} must be named.",
      call = call
    )
  }
  if (anyDuplicated(dot_names) > 0) {
    dup_names <- unique(dot_names[duplicated(dot_names)])
    cli::cli_abort(
      "{cli::qty(length(dup_names))}Argument{?s} {.arg {dup_names}}
       {cli::qty(length(dup_names))}{?is/are} given more than once in
       {.arg ...}.",
      call = call
    )
  }

  controlled <- intersect(dot_names, survfit_dots_controlled)
  if (length(controlled) > 0) {
    cli::cli_abort(
      c(
        "{cli::qty(length(controlled))}Argument{?s} {.arg {controlled}}
         cannot be passed to {.fn survival::survfit}.",
        i = "{.fn censored_survival_table} sets the formula and data and
             removes rows with missing values."
      ),
      call = call
    )
  }

  unknown <- setdiff(dot_names, survfit_dots_allowed)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{cli::qty(length(unknown))}Argument{?s} {.arg {unknown}}
         {cli::qty(length(unknown))}{?is not an argument/are not arguments}
         of {.fn survival::survfit}.",
        i = "Allowed arguments are {.arg {survfit_dots_allowed}}."
      ),
      call = call
    )
  }

  if (!is.null(dots$conf.type)) {
    rlang::arg_match0(
      dots$conf.type,
      c("log", "log-log", "plain", "logit", "arcsin", "none"),
      arg_nm = "conf.type",
      error_call = call
    )
  }
  if (!is.null(dots$conf.int)) {
    check_number_decimal(dots$conf.int, arg = "conf.int", call = call)
    if (dots$conf.int <= 0 || dots$conf.int >= 1) {
      cli::cli_abort(
        "{.arg conf.int} must be greater than 0 and less than 1, not
         {dots$conf.int}.",
        call = call
      )
    }
  }

  if (method == "survival_sas") {
    unsupported <- intersect(dot_names, survfit_sas_unsupported)
    if (length(unsupported) > 0) {
      cli::cli_abort(
        c(
          "{.code method = \"survival_sas\"} cannot use
           {.arg {unsupported}}.",
          i = "Use {.code method = \"survival\"} to set
               {.arg {unsupported}}."
        ),
        call = call
      )
    }
    required_opts <- c(survfit_sas_options, survfit_sas_defaults)
    for (nm in intersect(dot_names, names(required_opts))) {
      required <- required_opts[[nm]]
      same_value <- isTRUE(all.equal(dots[[nm]], required))
      if (!same_value) {
        cli::cli_abort(
          c(
            "{.code method = \"survival_sas\"} requires
             {.code {nm} = {deparse(required)}}, not
             {.code {deparse(dots[[nm]])}}.",
            i = "Use {.code method = \"survival\"} to set {.arg {nm}}."
          ),
          call = call
        )
      }
    }
  }

  invisible(NULL)
}

check_surv_type <- function(type, times, call = rlang::caller_env()) {
  num_times <- length(times)
  if (is.null(type)) {
    if (num_times == 2) {
      return("interval")
    }
    return("right")
  }
  type <- rlang::arg_match(
    type,
    c("right", "left", "interval"),
    error_call = call
  )
  needed <- 1
  if (type == "interval") {
    needed <- 2
  }
  if (num_times != needed) {
    cli::cli_abort(
      "{.code type = {.str {type}}} requires {needed} {.arg time}
       column{?s}, not {num_times}.",
      call = call
    )
  }
  type
}

# Make the unevaluated formula `survival::Surv(time, event, time2) ~ groups`
# from the column names selected by tidyselect. `time2` is included for
# interval censoring (two `time` columns). `type` is included unless it is
# "right", the Surv() default. The right-hand side is `1` when there are no
# groups.
surv_fit_formula <- function(
  times,
  event,
  group = character(0),
  type = "right"
) {
  surv_args <- list(
    time = rlang::sym(times[1]),
    event = rlang::sym(event)
  )
  if (length(times) == 2) {
    surv_args$time2 <- rlang::sym(times[2])
  }
  if (type != "right") {
    surv_args$type <- type
  }
  lhs <- rlang::call2("Surv", .ns = "survival", !!!surv_args)

  rhs <- 1
  if (length(group) > 0) {
    rhs <- purrr::reduce(
      rlang::syms(group),
      \(left, right) rlang::call2("+", left, right)
    )
  }
  rlang::call2("~", lhs, rhs)
}

# ------------------------------------------------------------------------------
# Make the list of arguments for sas_proc() that matches a survfit() call.
# `survfit_opts` are the survfit() arguments (`call_opts` and those passed in
# `...`) and `settings` has the `time`, `event`, and `group` column names.
#
# Right censoring uses `Proc Lifetest`. Its default confidence limits are
# log-log (survfit() uses "log"), so `conftype=` is written only when it
# differs from the SAS default. The same goes for `alpha=`. `Proc Lifetest`
# cannot handle left censoring, so left and interval censoring use
# `Proc Iclifetest`. It needs the data as (lower, upper) pairs with a missing
# lower time for left censoring and a missing upper time for right censoring,
# instead of the event codes used by survival::Surv().
# `timefix` has no SAS equivalent.
censored_survival_sas_code <- function(survfit_opts, settings) {
  strata <- NULL
  if (length(settings$group) > 0) {
    strata <- "&group"
  }

  if (settings$type %in% c("left", "interval")) {
    return(
      purrr::compact(list(
        proc = "iclifetest",
        time = "(&lower, &upper)",
        strata = strata
      ))
    )
  }

  proc_options <- character(0)
  conf_type <- survfit_opts$conf.type %||% "log"
  sas_conf_type <- survfit_sas_conf_types[[conf_type]]
  if (!is.null(sas_conf_type) && sas_conf_type != "loglog") {
    proc_options <- c(proc_options, conftype = sas_conf_type)
  }
  conf_int <- survfit_opts$conf.int %||% 0.95
  if (!isTRUE(all.equal(conf_int, 0.95))) {
    proc_options <- c(proc_options, alpha = format(1 - conf_int))
  }
  if (length(proc_options) == 0) {
    proc_options <- NULL
  }

  purrr::compact(list(
    proc = "lifetest",
    options = proc_options,
    time = "&time*&censor(0)",
    strata = strata
  ))
}

# survfit() `conf.type` values and the `Proc Lifetest` `conftype=` values. SAS
# has no option for "none".
survfit_sas_conf_types <- list(
  log = "log",
  `log-log` = "loglog",
  plain = "linear",
  logit = "logit",
  arcsin = "asinsqrt"
)

# Replace the `strata` column of `x` (labels such as "arm=a, site=s1" from a
# survdiff or survfit fit) with one column per `group` variable. `ptype` is a
# zero-row version of the data that gives the column types and factor levels.
#
# The labels have the form "g1=v1, g2=v2" for the `group` names in order, so
# each value is cut at the next known ", g=" prefix instead of splitting on
# every "=" and ", " (which can be in the values). survival::strata() pads the
# labels with trailing spaces, so those are removed from the last value.
strata_to_columns <- function(x, ptype, group, call = rlang::caller_env()) {
  if (length(group) == 0 || !"strata" %in% names(x)) {
    return(x)
  }
  strata_labels <- as.character(x$strata)
  values <- parse_strata_labels(strata_labels, group, call = call)

  keys <- list()
  for (col in group) {
    keys[[col]] <- cast_strata_values(values[[col]], ptype[[col]], col, call)
  }
  other_cols <- setdiff(names(x), "strata")
  dplyr::as_tibble(c(keys, as.list(x)[other_cols]))
}

# Returns a list with a character vector of values for each `group` name.
parse_strata_labels <- function(labels, group, call = rlang::caller_env()) {
  prefixes <- paste0(c("", rep(", ", length(group) - 1)), group, "=")
  rest <- labels
  is_bad <- !startsWith(rest, prefixes[1])
  rest <- substring(rest, nchar(prefixes[1]) + 1)
  values <- vector("list", length(group))
  for (i in seq_along(group)[-1]) {
    pos <- regexpr(prefixes[i], rest, fixed = TRUE)
    is_bad <- is_bad | pos < 0
    values[[i - 1]] <- substring(rest, 1, pos - 1)
    rest <- substring(rest, pos + nchar(prefixes[i]))
  }
  values[[length(group)]] <- sub(" +$", "", rest)

  if (any(is_bad)) {
    bad <- unique(labels[is_bad])
    cli::cli_abort(
      "{cli::qty(length(bad))}Strat{?um/a} {.val {bad}} {?does/do} not have
       the form {.val {paste0(group, '=', collapse = ', ')}}.",
      call = call
    )
  }
  rlang::set_names(values, group)
}

# Convert the character values for one group column to the type of the
# prototype column.
cast_strata_values <- function(values, ptype, col, call = rlang::caller_env()) {
  if (is.character(ptype)) {
    return(values)
  }
  if (is.factor(ptype)) {
    # Compare without trailing spaces in case the last value lost real ones.
    lvls <- levels(ptype)
    idx <- match(sub(" +$", "", values), sub(" +$", "", lvls))
    if (anyNA(idx)) {
      unknown <- unique(values[is.na(idx)])
      cli::cli_abort(
        "{cli::qty(length(unknown))}Value{?s} {.val {unknown}} {?is/are} not
         {?a level/levels} of the {.field {col}} column.",
        call = call
      )
    }
    return(factor(lvls[idx], levels = lvls))
  }
  cli::cli_abort(
    "The {.field {col}} column must be a factor or character vector, not
     {.cls {class(ptype)}}.",
    call = call
  )
}
