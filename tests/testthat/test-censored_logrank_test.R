test_that("censored_logrank_test() matches survdiff() for two arms", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  res <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P,
    data = trial
  )

  expect_s3_class(res, c("censored_logrank_test", "segue_object"))
  expect_named(
    tidy(res),
    c("statistic", "p.value", "parameter", "method", "alternative")
  )
  expect_equal(unname(tidy(res)$statistic), fit$chisq)
  expect_equal(unname(tidy(res)$parameter), 1)
  expect_identical(tidy(res)$p.value, fit$pvalue)
  expect_equal(tidy(res)$method, "Log-rank test")
  expect_equal(tidy(res)$alternative, "two.sided")
})

test_that("censored_logrank_test() matches survdiff() with strata", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  res <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
    strata = c(STRAT1, STRAT2),
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P +
      survival::strata(STRAT1, STRAT2),
    data = trial
  )

  expect_equal(unname(tidy(res)$statistic), fit$chisq)
  expect_equal(tidy(res)$p.value, fit$pvalue)
  expect_equal(tidy(res)$method, "Stratified log-rank test")

  lesser <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
    strata = c(STRAT1, STRAT2),
    alternative = "lesser"
  )
  expect_equal(
    unname(tidy(lesser)$statistic),
    sum(fit$obs[2, ] - fit$exp[2, ]) / sqrt(fit$var[2, 2])
  )
  expect_equal(res$options$strata, c("STRAT1", "STRAT2"))
  expect_equal(
    res$code$r,
    list(quote(
      survival::survdiff(
        Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1, STRAT2),
        data = data,
        rho = 0
      )
    ))
  )
})

test_that("censored_logrank_test() selects strata with tidyselect", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  res_c <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
    strata = c(STRAT1, STRAT2)
  )
  res_helper <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
    strata = starts_with("STRAT")
  )

  expect_equal(tidy(res_helper), tidy(res_c))
  expect_equal(res_helper$options$strata, c("STRAT1", "STRAT2"))
})

test_that("censored_logrank_test() computes one-sided p-values from z", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P,
    data = trial
  )
  lesser <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
    alternative = "lesser"
  )
  greater <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
    alternative = "greater"
  )
  z <- unname((fit$obs[2] - fit$exp[2]) / sqrt(fit$var[2, 2]))

  expect_named(
    tidy(lesser),
    c("statistic", "p.value", "method", "alternative")
  )
  expect_equal(z^2, fit$chisq)
  expect_equal(unname(tidy(lesser)$statistic), z)
  expect_equal(tidy(lesser)$alternative, "less")
  expect_equal(tidy(greater)$alternative, "greater")
  expect_equal(tidy(lesser)$p.value, stats::pnorm(z))
  expect_equal(
    tidy(greater)$p.value,
    stats::pnorm(z, lower.tail = FALSE)
  )
  expect_equal(lesser$options$alternative, "lesser")
  expect_equal(greater$options$alternative, "greater")
})

test_that("censored_logrank_test() compares against `reference_level`", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  res <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
  )
  res_flipped <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
    reference_level = "Experimental"
  )

  expect_equal(tidy(res_flipped), tidy(res))
  expect_equal(res_flipped$options$reference_level, "Experimental")

  res$options$alternative <- "lesser"
  res_flipped$options$alternative <- "lesser"
  expect_equal(
    unname(tidy(res_flipped)$statistic),
    -unname(tidy(res)$statistic)
  )
})

test_that("censored_logrank_test() matches survdiff(rho = 1) for peto_peto", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  res <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
    weights = "peto_peto"
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P,
    data = trial,
    rho = 1
  )

  expect_equal(unname(tidy(res)$statistic), fit$chisq)
  expect_equal(tidy(res)$p.value, fit$pvalue)
  expect_equal(tidy(res)$method, "Peto-Peto test")
  expect_equal(res$options$weights, "peto_peto")
  expect_equal(
    res$code$r,
    list(quote(
      survival::survdiff(
        Surv(AVAL, EVENT) ~ TRT01P,
        data = data,
        rho = 1
      )
    ))
  )
})

test_that("censored_logrank_test() runs one test of all arms", {
  skip_if_not_installed("survival", "3.8-0")
  trial3 <- simulate_trial3()
  res <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial3,
    strata = STRAT1
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P + survival::strata(STRAT1),
    data = trial3
  )

  expect_named(
    tidy(res),
    c("statistic", "p.value", "parameter", "method", "alternative")
  )
  expect_equal(tidy(res)$method, "Stratified log-rank test")
  expect_equal(unname(tidy(res)$statistic), fit$chisq)
  expect_equal(unname(tidy(res)$parameter), 2)
  expect_equal(tidy(res)$p.value, fit$pvalue)
  expect_length(res$results, 1)
  expect_null(res$options$reference_level)
  expect_equal(
    res$code$r,
    list(quote(survival::survdiff(
      Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1),
      data = data,
      rho = 0
    )))
  )
  expect_null(res$code$sas[[1]]$where)
})

test_that("alt_tidy_survdiff() gives one row for the chi-square test", {
  skip_if_not_installed("survival", "3.8-0")
  trial3 <- simulate_trial3()
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P,
    data = trial3
  )

  expect_equal(
    alt_tidy_survdiff(fit, "Log-rank test"),
    dplyr::tibble(
      statistic = c("chi-squared" = fit$chisq),
      p.value = fit$pvalue,
      parameter = c(df = 2),
      method = "Log-rank test",
      alternative = "two.sided"
    )
  )

  trial3$EVENT <- 0L
  no_events <- suppressWarnings(survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P,
    data = trial3
  ))
  expect_equal(
    alt_tidy_survdiff(no_events, "Log-rank test"),
    dplyr::tibble(
      statistic = c("chi-squared" = NA_real_),
      p.value = NA_real_,
      parameter = c(df = NA_real_),
      method = "Log-rank test",
      alternative = "two.sided"
    )
  )
})

test_that("alt_tidy_survdiff() gives a z test for one group, like print.survdiff()", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  one_sample <- function(rate) {
    trial$expected <- exp(-rate * trial$AVAL)
    survival::survdiff(
      survival::Surv(AVAL, EVENT) ~ offset(expected),
      data = trial
    )
  }
  fewer <- one_sample(0.01)
  more <- one_sample(0.0005)

  expect_equal(
    alt_tidy_survdiff(fewer, "One-sample log-rank test"),
    dplyr::tibble(
      statistic = c(z = sqrt(fewer$chisq)),
      p.value = fewer$pvalue,
      method = "One-sample log-rank test",
      alternative = "two.sided"
    )
  )
  expect_lt(more$exp, more$obs)
  expect_equal(
    unname(alt_tidy_survdiff(more, "One-sample log-rank test")$statistic),
    -sqrt(more$chisq)
  )
})

test_that("alt_tidy_survdiff() reports the test that print.survdiff() reports", {
  skip_if_not_installed("survival", "3.8-0")
  cases <- survdiff_cases()
  one_group <- 0
  for (case in names(cases)) {
    fit <- cases[[case]]
    printed <- printed_survdiff_test(fit)
    res <- alt_tidy_survdiff(fit, "Log-rank test")

    expect_equal(res$p.value, printed$p.value, tolerance = 1e-10, label = case)
    expect_equal(res$method, "Log-rank test", label = case)
    expect_equal(res$alternative, "two.sided", label = case)
    if (length(fit$n) == 1) {
      one_group <- one_group + 1
      expect_named(res, c("statistic", "p.value", "method", "alternative"))
      expect_equal(names(res$statistic), "z", label = case)
      expect_equal(
        unname(res$statistic),
        printed$z,
        tolerance = 1e-10,
        label = case
      )
    } else {
      expect_named(
        res,
        c("statistic", "p.value", "parameter", "method", "alternative")
      )
      expect_equal(unname(res$statistic), fit$chisq, label = case)
      expect_equal(unname(res$parameter), printed$df, label = case)
    }
  }
  expect_equal(one_group, 7)
})

test_that("alt_tidy_survdiff() gives NA when print.survdiff() shows 0 degrees of freedom", {
  skip_if_not_installed("survival", "3.8-0")
  trial3 <- simulate_trial3()
  first_event <- min(trial3$AVAL[trial3$EVENT == 1])
  treated <- trial3$TRT01P != "Control"
  trial3$AVAL[treated] <- first_event / 2
  trial3$EVENT[treated] <- 0L
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P,
    data = trial3
  )
  res <- alt_tidy_survdiff(fit, "Log-rank test")

  expect_equal(printed_survdiff_test(fit)$df, 0)
  expect_identical(unname(res$statistic), NA_real_)
  expect_identical(unname(res$parameter), NA_real_)
  expect_identical(res$p.value, NA_real_)
})

test_that("censored_logrank_test() matches survdiff() with and without strata", {
  skip_if_not_installed("survival", "3.8-0")
  trials <- list(two = simulate_trial(), three = simulate_trial3())
  strata_sets <- list(
    two = list(character(), "STRAT1", c("STRAT1", "STRAT2")),
    three = list(character(), "STRAT1")
  )
  rhos <- c(log_rank = 0, peto_peto = 1)
  for (arms in names(trials)) {
    trial <- trials[[arms]]
    for (strata in strata_sets[[arms]]) {
      for (weights in names(rhos)) {
        case <- paste(arms, "arms, strata:", toString(strata), weights)
        formula <- survival::Surv(AVAL, EVENT) ~ TRT01P
        if (length(strata) > 0) {
          formula <- stats::reformulate(
            c("TRT01P", paste0("survival::strata(", toString(strata), ")")),
            response = quote(survival::Surv(AVAL, EVENT))
          )
        }
        fit <- survival::survdiff(formula, data = trial, rho = rhos[[weights]])
        printed <- printed_survdiff_test(fit)
        res <- censored_logrank_test(
          AVAL,
          event = EVENT,
          group = TRT01P,
          data = trial,
          strata = tidyselect::all_of(strata),
          weights = weights
        )

        expect_equal(unname(tidy(res)$statistic), fit$chisq, label = case)
        expect_equal(unname(tidy(res)$parameter), printed$df, label = case)
        expect_equal(
          tidy(res)$p.value,
          printed$p.value,
          tolerance = 1e-10,
          label = case
        )
        expect_equal(tidy(res)$method, logrank_label(res$options), label = case)

        if (arms == "two") {
          # With strata, `obs` and `exp` have one column per stratum.
          o_minus_e <- sum(as.matrix(fit$obs - fit$exp)[2, ])
          z <- o_minus_e / sqrt(fit$var[2, 2])
          greater <- censored_logrank_test(
            AVAL,
            event = EVENT,
            group = TRT01P,
            data = trial,
            strata = tidyselect::all_of(strata),
            weights = weights,
            alternative = "greater"
          )
          expect_equal(unname(tidy(greater)$statistic), z, label = case)
          expect_equal(z^2, fit$chisq, label = case)
          expect_equal(
            tidy(greater)$p.value,
            stats::pnorm(z, lower.tail = FALSE),
            label = case
          )
        }
      }
    }
  }
})

test_that("censored_logrank_test() uses the first factor level as the reference", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  trial$TRT01P <- factor(trial$TRT01P, levels = c("Experimental", "Control"))
  res <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
  )

  expect_equal(res$options$reference_level, "Experimental")
})

test_that("censored_logrank_test() returns a segue object", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  res <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial
  )

  expect_s3_class(res$results[[1]], "survdiff")
  expect_equal(
    res$options,
    list(
      alternative = "two_sided",
      weights = "log_rank",
      reference_level = "Control",
      strata = character()
    )
  )
  expect_equal(res$data_characteristics$total, 300L)
  expect_equal(
    res$data_characteristics$events,
    c(
      Control = sum(trial$EVENT[trial$TRT01P == "Control"]),
      Experimental = sum(trial$EVENT[trial$TRT01P == "Experimental"])
    )
  )
  expect_equal(
    res$code$r,
    list(quote(
      survival::survdiff(
        Surv(AVAL, EVENT) ~ TRT01P,
        data = data,
        rho = 0
      )
    ))
  )
  expect_equal(res$results[[1]]$call, res$code$r[[1]])
})

test_that("censored_logrank_test() drops and counts missing values", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  trial$AVAL[1] <- NA
  trial$EVENT[2] <- NA
  trial$TRT01P[3] <- NA
  trial$STRAT1[4] <- NA
  trial$STRAT2[5] <- NA
  complete <- trial[-(1:4), ]

  res <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial,
    strata = STRAT1
  )
  res_complete <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = complete,
    strata = STRAT1
  )

  expect_equal(tidy(res), tidy(res_complete))
  expect_equal(res$data_characteristics$missing, 4L)
  expect_equal(res$data_characteristics$total, 296L)
  expect_equal(
    res$data_characteristics$events,
    res_complete$data_characteristics$events
  )

  res_unstratified <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial
  )
  expect_equal(res_unstratified$data_characteristics$missing, 3L)
})

test_that("censored_logrank_test() warns about arms without complete rows", {
  skip_if_not_installed("survival", "3.8-0")
  trial3 <- simulate_trial3()
  trial3$STRAT1[trial3$TRT01P == "High dose"] <- NA

  expect_snapshot(
    res <- censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial3,
      strata = STRAT1
    )
  )
  expect_equal(unname(tidy(res)$parameter), 1)

  expect_no_warning(
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial3[trial3$TRT01P != "High dose", ],
      strata = STRAT1
    )
  )
})

test_that("censored_logrank_test() uses the first arm with complete rows as the default reference", {
  skip_if_not_installed("survival", "3.8-0")
  trial3 <- simulate_trial3()
  trial3$STRAT1[trial3$TRT01P == "Control"] <- NA

  expect_snapshot(
    res <- censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial3,
      strata = STRAT1
    )
  )
  expect_equal(res$options$reference_level, "Low dose")

  lesser <- suppressWarnings(censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial3,
    strata = STRAT1,
    alternative = "lesser"
  ))
  expect_equal(tidy(lesser)$alternative, "less")
  expect_equal(unname(tidy(lesser)$statistic)^2, unname(tidy(res)$statistic))
})

test_that("censored_logrank_test() errors if the reference arm has no complete rows", {
  skip_if_not_installed("survival", "3.8-0")
  trial3 <- simulate_trial3()
  trial3$STRAT1[trial3$TRT01P == "Control"] <- NA

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial3,
      strata = STRAT1,
      reference_level = "Control"
    )
  )
})

test_that("censored_logrank_test() returns NA if a test can't be computed", {
  skip_if_not_installed("survival", "3.8-0")
  no_events <- simulate_trial()
  no_events$EVENT <- 0L
  expect_snapshot(
    res <- censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = no_events
    )
  )
  expect_identical(unname(tidy(res)$statistic), NA_real_)
  expect_identical(unname(tidy(res)$parameter), NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)

  no_events3 <- simulate_trial3()
  no_events3$EVENT <- 0L
  expect_snapshot(
    res <- censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = no_events3
    )
  )
  expect_identical(unname(tidy(res)$statistic), NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)

  # All Control patients are censored before the first event.
  no_overlap <- simulate_trial()
  is_control <- no_overlap$TRT01P == "Control"
  no_overlap$AVAL[is_control] <- 1
  no_overlap$EVENT[is_control] <- 0L
  no_overlap$AVAL[!is_control] <- no_overlap$AVAL[!is_control] + 1
  expect_snapshot(
    res <- censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = no_overlap
    )
  )
  expect_identical(unname(tidy(res)$statistic), NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)
})

test_that("censored_logrank_test() ignores the global na.action option", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  trial$AVAL[1] <- NA
  rlang::local_options(na.action = "na.fail")

  res <- censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial
  )
  expect_equal(res$data_characteristics$missing, 1L)
  expect_equal(
    tidy(res),
    tidy(censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial[-1, ]
    ))
  )
})

test_that("censored_logrank_test() errors on missing values with `na_rm = FALSE`", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  trial$AVAL[1] <- NA
  trial$TRT01P[2:3] <- NA
  trial$STRAT2[4] <- NA

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial,
      na_rm = FALSE
    )
  )
  expect_no_error(
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial[-(1:3), ],
      na_rm = FALSE
    )
  )
})

test_that("censored_logrank_test() validates inputs", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  trial$AVAL_CHR <- as.character(trial$AVAL)
  trial$AVAL_NEG <- trial$AVAL - 1000
  trial$AVAL_INF <- trial$AVAL / 0
  trial$EVENT_CHR <- as.character(trial$EVENT)
  trial$EVENT_LGL <- trial$EVENT == 1
  trial$EVENT_HALF <- trial$EVENT / 2
  trial$EVENT_12 <- trial$EVENT + 1
  trial$TRT01P_CHR <- as.character(trial$TRT01P)
  trial$STRAT1_CHR <- as.character(trial$STRAT1)

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = as.list(trial)
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      c(AVAL, AVAL_NEG),
      event = EVENT,
      group = TRT01P,
      data = trial
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = NOT_A_COLUMN,
      group = TRT01P,
      data = trial
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(AVAL_CHR, event = EVENT, group = TRT01P, data = trial)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(AVAL_NEG, event = EVENT, group = TRT01P, data = trial)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(AVAL_INF, event = EVENT, group = TRT01P, data = trial)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(AVAL, event = EVENT_CHR, group = TRT01P, data = trial)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(AVAL, event = EVENT_LGL, group = TRT01P, data = trial)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT_HALF,
      group = TRT01P,
      data = trial
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(AVAL, event = EVENT_12, group = TRT01P, data = trial)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(AVAL, event = EVENT, group = AVAL, data = trial)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = c(TRT01P, STRAT1),
      data = trial
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(AVAL, event = EVENT, group = TRT01P_CHR, data = trial)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial,
      strata = AVAL
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial,
      strata = STRAT1_CHR
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial[trial$TRT01P == "Control", ]
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial,
      reference_level = "Placebo"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial,
      alternative = "two.sided"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial,
      weights = "gehan"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial,
      na_rm = "yes"
    )
  )
})

test_that("censored_logrank_test() allows one-sided tests and `reference_level` only with two arms", {
  skip_if_not_installed("survival", "3.8-0")
  trial3 <- simulate_trial3()

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial3,
      alternative = "lesser"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial3,
      reference_level = "Control"
    )
  )
})

test_that("censored_logrank_test() print method", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()
  expect_snapshot(
    res <- print(censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial
    ))
  )
  expect_s3_class(res, "censored_logrank_test")

  trial$AVAL[1:2] <- NA
  expect_snapshot(
    print(censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial,
      strata = STRAT1,
      alternative = "lesser",
      weights = "peto_peto"
    ))
  )
})

test_that("censored_logrank_test() print method for more than two arms", {
  skip_if_not_installed("survival", "3.8-0")
  trial3 <- simulate_trial3()
  expect_snapshot(
    print(censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial3,
      strata = STRAT1
    ))
  )
})

test_that("censored_logrank_test() shows R and SAS code", {
  skip_if_not_installed("survival", "3.8-0")
  trial <- simulate_trial()

  expect_snapshot(translate(censored_logrank_test(
    AVAL,
    event = EVENT,
    group = TRT01P,
    data = trial
  )))
  expect_snapshot(
    translate(censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial,
      strata = c(STRAT1, STRAT2),
      weights = "peto_peto"
    ))
  )

  trial3 <- simulate_trial3()
  expect_snapshot(
    translate(censored_logrank_test(
      AVAL,
      event = EVENT,
      group = TRT01P,
      data = trial3,
      strata = STRAT1
    ))
  )
})
