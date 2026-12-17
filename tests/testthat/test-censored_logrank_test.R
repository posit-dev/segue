test_that("censored_logrank_test() matches survdiff() for two arms", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  res <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise"
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P,
    data = trial
  )

  expect_s3_class(res, c("censored_logrank_test", "segue_object"))
  expect_named(
    tidy(res),
    c(
      "group1",
      "group2",
      "o_minus_e",
      "variance",
      "statistic",
      "parameter",
      "p.value",
      "method",
      "alternative"
    )
  )
  expect_equal(tidy(res)$group1, "Experimental")
  expect_equal(tidy(res)$group2, "Control")
  expect_equal(tidy(res)$o_minus_e, fit$obs[2] - fit$exp[2])
  expect_equal(tidy(res)$variance, fit$var[2, 2])
  expect_equal(tidy(res)$statistic, fit$chisq)
  expect_equal(tidy(res)$parameter, 1)
  expect_identical(tidy(res)$p.value, fit$pvalue)
  expect_equal(tidy(res)$method, "Log-rank test")
  expect_equal(tidy(res)$alternative, "two_sided")
})

test_that("censored_logrank_test() matches survdiff() with strata", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  res <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    strata = c(STRAT1, STRAT2),
    method = "pairwise"
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P +
      survival::strata(STRAT1, STRAT2),
    data = trial
  )

  expect_equal(
    tidy(res)$o_minus_e,
    sum(fit$obs[2, ] - fit$exp[2, ])
  )
  expect_equal(tidy(res)$variance, fit$var[2, 2])
  expect_equal(tidy(res)$statistic, fit$chisq)
  expect_equal(tidy(res)$p.value, fit$pvalue)
  expect_equal(tidy(res)$method, "Stratified log-rank test")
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
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  res_c <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    strata = c(STRAT1, STRAT2)
  )
  res_helper <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    strata = starts_with("STRAT")
  )

  expect_equal(tidy(res_helper), tidy(res_c))
  expect_equal(res_helper$options$strata, c("STRAT1", "STRAT2"))
})

test_that("censored_logrank_test() computes one-sided p-values from z", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  two_sided <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise"
  )
  lesser <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise",
    alternative = "lesser"
  )
  greater <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise",
    alternative = "greater"
  )
  z <- tidy(two_sided)$o_minus_e / sqrt(tidy(two_sided)$variance)

  expect_named(
    tidy(lesser),
    c(
      "group1",
      "group2",
      "o_minus_e",
      "variance",
      "statistic",
      "p.value",
      "method",
      "alternative"
    )
  )
  expect_equal(z^2, tidy(two_sided)$statistic)
  expect_identical(tidy(lesser)$statistic, z)
  expect_equal(tidy(lesser)$alternative, "lesser")
  expect_identical(tidy(lesser)$p.value, stats::pnorm(z))
  expect_identical(
    tidy(greater)$p.value,
    stats::pnorm(z, lower.tail = FALSE)
  )
  expect_equal(lesser$options$alternative, "lesser")
  expect_equal(greater$options$alternative, "greater")
})

test_that("censored_logrank_test() compares against `reference_level`", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  res <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise"
  )
  res_flipped <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise",
    reference_level = "Experimental"
  )

  expect_equal(tidy(res_flipped)$group1, "Control")
  expect_equal(tidy(res_flipped)$group2, "Experimental")
  expect_equal(
    tidy(res_flipped)$o_minus_e,
    -tidy(res)$o_minus_e
  )
  expect_equal(tidy(res_flipped)$statistic, tidy(res)$statistic)
  expect_equal(tidy(res_flipped)$p.value, tidy(res)$p.value)
  expect_equal(res_flipped$options$reference_level, "Experimental")
})

test_that("censored_logrank_test() matches survdiff(rho = 1) for peto_peto", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  res <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise",
    weights = "peto_peto"
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P,
    data = trial,
    rho = 1
  )

  expect_equal(tidy(res)$o_minus_e, fit$obs[2] - fit$exp[2])
  expect_equal(tidy(res)$variance, fit$var[2, 2])
  expect_equal(tidy(res)$statistic, fit$chisq)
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

test_that("censored_logrank_test() compares each arm against the reference", {
  skip_if_not_installed("survival")
  trial3 <- simulate_trial3()
  res <- censored_logrank_test(
    trial3,
    AVAL,
    EVENT,
    TRT01P,
    strata = STRAT1,
    method = "pairwise"
  )
  fit_low <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P + survival::strata(STRAT1),
    data = trial3[trial3$TRT01P %in% c("Control", "Low dose"), ]
  )
  fit_high <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P + survival::strata(STRAT1),
    data = trial3[trial3$TRT01P %in% c("Control", "High dose"), ]
  )

  expect_equal(tidy(res)$group1, c("Low dose", "High dose"))
  expect_equal(tidy(res)$group2, c("Control", "Control"))
  expect_equal(
    tidy(res)$o_minus_e,
    c(
      sum(fit_low$obs[2, ] - fit_low$exp[2, ]),
      sum(fit_high$obs[2, ] - fit_high$exp[2, ])
    )
  )
  expect_equal(
    tidy(res)$p.value,
    c(fit_low$pvalue, fit_high$pvalue)
  )
  expect_length(res$results, 2)
  expect_equal(
    res$code$r,
    list(
      quote(survival::survdiff(
        Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1),
        data = data,
        subset = TRT01P %in% c("Control", "Low dose"),
        rho = 0
      )),
      quote(survival::survdiff(
        Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1),
        data = data,
        subset = TRT01P %in% c("Control", "High dose"),
        rho = 0
      ))
    )
  )
})

test_that("censored_logrank_test() runs a global test of all arms", {
  skip_if_not_installed("survival")
  trial3 <- simulate_trial3()
  res <- censored_logrank_test(
    trial3,
    AVAL,
    EVENT,
    TRT01P,
    strata = STRAT1
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P + survival::strata(STRAT1),
    data = trial3
  )

  expect_named(
    tidy(res),
    c("statistic", "parameter", "p.value", "method", "alternative")
  )
  expect_equal(tidy(res)$method, "Stratified log-rank test")
  expect_equal(tidy(res)$statistic, fit$chisq)
  expect_equal(tidy(res)$parameter, 2)
  expect_equal(tidy(res)$p.value, fit$pvalue)
  expect_length(res$results, 1)
  expect_equal(res$options$method, "global")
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

test_that("censored_logrank_test() gives the same p-value for both methods with two arms", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  pairwise <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise"
  )
  global <- censored_logrank_test(trial, AVAL, EVENT, TRT01P)

  expect_equal(tidy(global)$p.value, tidy(pairwise)$p.value)
  expect_equal(tidy(global)$parameter, 1)
})

test_that("censored_logrank_test() uses the first factor level as the reference", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  trial$TRT01P <- factor(trial$TRT01P, levels = c("Experimental", "Control"))
  res <- censored_logrank_test(
    trial,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise"
  )

  expect_equal(tidy(res)$group1, "Control")
  expect_equal(tidy(res)$group2, "Experimental")
  expect_equal(res$options$reference_level, "Experimental")
})

test_that("censored_logrank_test() handles a reference arm that isn't first", {
  skip_if_not_installed("survival")
  trial3 <- simulate_trial3()
  res <- censored_logrank_test(
    trial3,
    AVAL,
    EVENT,
    TRT01P,
    method = "pairwise",
    reference_level = "Low dose"
  )
  fit_control <- survival::survdiff(
    survival::Surv(AVAL, EVENT) ~ TRT01P,
    data = trial3[trial3$TRT01P %in% c("Control", "Low dose"), ]
  )

  expect_equal(tidy(res)$group1, c("Control", "High dose"))
  expect_equal(
    tidy(res)$o_minus_e[1],
    fit_control$obs[1] - fit_control$exp[1]
  )
  expect_equal(tidy(res)$p.value[1], fit_control$pvalue)
})

test_that("censored_logrank_test() returns a segue object", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  res <- censored_logrank_test(trial, AVAL, EVENT, TRT01P)

  expect_s3_class(res$results[[1]], "survdiff")
  expect_equal(
    res$options,
    list(
      method = "global",
      alternative = "two_sided",
      weights = "log_rank",
      reference_level = NULL,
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
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  trial$AVAL[1] <- NA
  trial$EVENT[2] <- NA
  trial$TRT01P[3] <- NA
  trial$STRAT1[4] <- NA
  trial$STRAT2[5] <- NA
  complete <- trial[-(1:4), ]

  res <- censored_logrank_test(trial, AVAL, EVENT, TRT01P, strata = STRAT1)
  res_complete <- censored_logrank_test(
    complete,
    AVAL,
    EVENT,
    TRT01P,
    strata = STRAT1
  )

  expect_equal(tidy(res), tidy(res_complete))
  expect_equal(res$data_characteristics$missing, 4L)
  expect_equal(res$data_characteristics$total, 296L)
  expect_equal(
    res$data_characteristics$events,
    res_complete$data_characteristics$events
  )

  res_unstratified <- censored_logrank_test(trial, AVAL, EVENT, TRT01P)
  expect_equal(res_unstratified$data_characteristics$missing, 3L)
})

test_that("censored_logrank_test() warns about arms without complete rows", {
  skip_if_not_installed("survival")
  trial3 <- simulate_trial3()
  trial3$STRAT1[trial3$TRT01P == "High dose"] <- NA

  expect_snapshot(
    res <- censored_logrank_test(
      trial3,
      AVAL,
      EVENT,
      TRT01P,
      strata = STRAT1,
      method = "pairwise"
    )
  )
  expect_equal(tidy(res)$group1, "Low dose")

  expect_no_warning(
    censored_logrank_test(
      trial3[trial3$TRT01P != "High dose", ],
      AVAL,
      EVENT,
      TRT01P,
      strata = STRAT1
    )
  )
})

test_that("censored_logrank_test() errors if the reference arm has no complete rows", {
  skip_if_not_installed("survival")
  trial3 <- simulate_trial3()
  trial3$STRAT1[trial3$TRT01P == "Control"] <- NA

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      trial3,
      AVAL,
      EVENT,
      TRT01P,
      strata = STRAT1,
      method = "pairwise"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      trial3,
      AVAL,
      EVENT,
      TRT01P,
      strata = STRAT1,
      method = "pairwise",
      reference_level = "Control"
    )
  )
})

test_that("censored_logrank_test() returns NA if a test can't be computed", {
  skip_if_not_installed("survival")
  no_events <- simulate_trial()
  no_events$EVENT <- 0L
  expect_snapshot(
    res <- censored_logrank_test(no_events, AVAL, EVENT, TRT01P)
  )
  expect_identical(tidy(res)$statistic, NA_real_)
  expect_identical(tidy(res)$parameter, NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)

  no_events3 <- simulate_trial3()
  no_events3$EVENT <- 0L
  expect_snapshot(
    res <- censored_logrank_test(
      no_events3,
      AVAL,
      EVENT,
      TRT01P
    )
  )
  expect_identical(tidy(res)$statistic, NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)

  # All Control patients are censored before the first event.
  no_overlap <- simulate_trial()
  is_control <- no_overlap$TRT01P == "Control"
  no_overlap$AVAL[is_control] <- 1
  no_overlap$EVENT[is_control] <- 0L
  no_overlap$AVAL[!is_control] <- no_overlap$AVAL[!is_control] + 1
  expect_snapshot(
    res <- censored_logrank_test(no_overlap, AVAL, EVENT, TRT01P)
  )
  expect_identical(tidy(res)$statistic, NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)
})

test_that("censored_logrank_test() ignores the global na.action option", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  trial$AVAL[1] <- NA
  rlang::local_options(na.action = "na.fail")

  res <- censored_logrank_test(trial, AVAL, EVENT, TRT01P)
  expect_equal(res$data_characteristics$missing, 1L)
  expect_equal(
    tidy(res),
    tidy(censored_logrank_test(trial[-1, ], AVAL, EVENT, TRT01P))
  )
})

test_that("censored_logrank_test() errors on missing values with `na_rm = FALSE`", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  trial$AVAL[1] <- NA
  trial$TRT01P[2:3] <- NA
  trial$STRAT2[4] <- NA

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, TRT01P, na_rm = FALSE)
  )
  expect_no_error(
    censored_logrank_test(
      trial[-(1:3), ],
      AVAL,
      EVENT,
      TRT01P,
      na_rm = FALSE
    )
  )
})

test_that("censored_logrank_test() validates inputs", {
  skip_if_not_installed("survival")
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
    censored_logrank_test(as.list(trial), AVAL, EVENT, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, c(AVAL, AVAL_NEG), EVENT, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, NOT_A_COLUMN, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL_CHR, EVENT, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL_NEG, EVENT, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL_INF, EVENT, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT_CHR, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT_LGL, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT_HALF, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT_12, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, AVAL)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, c(TRT01P, STRAT1))
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, TRT01P_CHR)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, TRT01P, strata = AVAL)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, TRT01P, strata = STRAT1_CHR)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      trial[trial$TRT01P == "Control", ],
      AVAL,
      EVENT,
      TRT01P
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      trial,
      AVAL,
      EVENT,
      TRT01P,
      method = "pairwise",
      reference_level = "Placebo"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      trial,
      AVAL,
      EVENT,
      TRT01P,
      alternative = "two.sided"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, TRT01P, weights = "gehan")
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, TRT01P, method = "all")
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, TRT01P, na_rm = "yes")
  )
})

test_that("censored_logrank_test() needs `method = \"pairwise\"` for one-sided tests and `reference_level`", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(trial, AVAL, EVENT, TRT01P, alternative = "lesser")
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      trial,
      AVAL,
      EVENT,
      TRT01P,
      reference_level = "Control"
    )
  )
})

test_that("censored_logrank_test() print method", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()
  expect_snapshot(
    res <- print(censored_logrank_test(trial, AVAL, EVENT, TRT01P))
  )
  expect_s3_class(res, "censored_logrank_test")

  trial$AVAL[1:2] <- NA
  expect_snapshot(
    print(censored_logrank_test(
      trial,
      AVAL,
      EVENT,
      TRT01P,
      strata = STRAT1,
      method = "pairwise",
      alternative = "lesser",
      weights = "peto_peto"
    ))
  )
})

test_that("censored_logrank_test() print method for the global test", {
  skip_if_not_installed("survival")
  trial3 <- simulate_trial3()
  expect_snapshot(
    print(censored_logrank_test(
      trial3,
      AVAL,
      EVENT,
      TRT01P,
      strata = STRAT1
    ))
  )
})

test_that("censored_logrank_test() shows R and SAS code", {
  skip_if_not_installed("survival")
  trial <- simulate_trial()

  expect_snapshot(translate(censored_logrank_test(trial, AVAL, EVENT, TRT01P)))
  expect_snapshot(
    translate(censored_logrank_test(
      trial,
      AVAL,
      EVENT,
      TRT01P,
      strata = c(STRAT1, STRAT2),
      weights = "peto_peto"
    ))
  )

  trial3 <- simulate_trial3()
  expect_snapshot(
    translate(censored_logrank_test(
      trial3,
      AVAL,
      EVENT,
      TRT01P,
      strata = STRAT1,
      method = "pairwise"
    ))
  )
  expect_snapshot(
    translate(censored_logrank_test(
      trial3,
      AVAL,
      EVENT,
      TRT01P,
      strata = STRAT1
    ))
  )
})
