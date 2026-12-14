test_that("censored_logrank_test() matches survdiff() for two arms", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  fit <- survival::survdiff(
    survival::Surv(AVAL, CNSR == 0) ~ TRT01P,
    data = adtte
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

test_that("censored_logrank_test() supports the `.data` and `.env` pronouns", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  event_code <- 0
  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, strata = STRAT1)
  res_pronouns <- censored_logrank_test(
    adtte,
    .data$AVAL,
    .data$CNSR == .env$event_code,
    .data$TRT01P,
    strata = STRAT1
  )

  expect_equal(tidy(res_pronouns), tidy(res))
})

test_that("censored_logrank_test() matches survdiff() with strata", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  res <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
    strata = c(STRAT1, STRAT2)
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, CNSR == 0) ~ TRT01P +
      survival::strata(STRAT1, STRAT2),
    data = adtte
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
        Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1, STRAT2),
        data = data,
        rho = 0
      )
    ))
  )
})

test_that("censored_logrank_test() selects strata with tidyselect", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  res_c <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
    strata = c(STRAT1, STRAT2)
  )
  res_helper <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
    strata = starts_with("STRAT")
  )

  expect_equal(tidy(res_helper), tidy(res_c))
  expect_equal(res_helper$options$strata, c("STRAT1", "STRAT2"))
})

test_that("censored_logrank_test() computes one-sided p-values from z", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  two_sided <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  lesser <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
    alternative = "lesser"
  )
  greater <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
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
  adtte <- simulate_adtte()
  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  res_flipped <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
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
  adtte <- simulate_adtte()
  res <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
    weights = "peto_peto"
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, CNSR == 0) ~ TRT01P,
    data = adtte,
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
        Surv(AVAL, CNSR == 0) ~ TRT01P,
        data = data,
        rho = 1
      )
    ))
  )
})

test_that("censored_logrank_test() compares each arm against the reference", {
  skip_if_not_installed("survival")
  adtte3 <- simulate_adtte3()
  res <- censored_logrank_test(
    adtte3,
    AVAL,
    CNSR == 0,
    TRT01P,
    strata = STRAT1
  )
  fit_low <- survival::survdiff(
    survival::Surv(AVAL, CNSR == 0) ~ TRT01P + survival::strata(STRAT1),
    data = adtte3[adtte3$TRT01P %in% c("Control", "Low dose"), ]
  )
  fit_high <- survival::survdiff(
    survival::Surv(AVAL, CNSR == 0) ~ TRT01P + survival::strata(STRAT1),
    data = adtte3[adtte3$TRT01P %in% c("Control", "High dose"), ]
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
        Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1),
        data = data,
        subset = TRT01P %in% c("Control", "Low dose"),
        rho = 0
      )),
      quote(survival::survdiff(
        Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1),
        data = data,
        subset = TRT01P %in% c("Control", "High dose"),
        rho = 0
      ))
    )
  )
})

test_that("censored_logrank_test() runs a global test of all arms", {
  skip_if_not_installed("survival")
  adtte3 <- simulate_adtte3()
  res <- censored_logrank_test(
    adtte3,
    AVAL,
    CNSR == 0,
    TRT01P,
    strata = STRAT1,
    method = "global"
  )
  fit <- survival::survdiff(
    survival::Surv(AVAL, CNSR == 0) ~ TRT01P + survival::strata(STRAT1),
    data = adtte3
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
      Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1),
      data = data,
      rho = 0
    )))
  )
  expect_null(res$code$sas[[1]]$where)
})

test_that("censored_logrank_test() gives the same p-value for both methods with two arms", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  pairwise <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  global <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
    method = "global"
  )

  expect_equal(tidy(global)$p.value, tidy(pairwise)$p.value)
  expect_equal(tidy(global)$parameter, 1)
})

test_that("censored_logrank_test() handles a reference arm that isn't first", {
  skip_if_not_installed("survival")
  adtte3 <- simulate_adtte3()
  res <- censored_logrank_test(
    adtte3,
    AVAL,
    CNSR == 0,
    TRT01P,
    reference_level = "Low dose"
  )
  fit_control <- survival::survdiff(
    survival::Surv(AVAL, CNSR == 0) ~ TRT01P,
    data = adtte3[adtte3$TRT01P %in% c("Control", "Low dose"), ]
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
  adtte <- simulate_adtte()
  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)

  expect_s3_class(res$results[[1]], "survdiff")
  expect_equal(
    res$options,
    list(
      method = "pairwise",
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
      Control = sum(adtte$CNSR[adtte$TRT01P == "Control"] == 0),
      Experimental = sum(adtte$CNSR[adtte$TRT01P == "Experimental"] == 0)
    )
  )
  expect_equal(
    res$code$r,
    list(quote(
      survival::survdiff(
        Surv(AVAL, CNSR == 0) ~ TRT01P,
        data = data,
        rho = 0
      )
    ))
  )
  expect_equal(res$results[[1]]$call, res$code$r[[1]])
})

test_that("censored_logrank_test() drops and counts missing values", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  adtte$AVAL[1] <- NA
  adtte$CNSR[2] <- NA
  adtte$TRT01P[3] <- NA
  adtte$STRAT1[4] <- NA
  adtte$STRAT2[5] <- NA
  complete <- adtte[-(1:4), ]

  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, strata = STRAT1)
  res_complete <- censored_logrank_test(
    complete,
    AVAL,
    CNSR == 0,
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

  res_unstratified <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  expect_equal(res_unstratified$data_characteristics$missing, 3L)
})

test_that("censored_logrank_test() warns about arms without complete rows", {
  skip_if_not_installed("survival")
  adtte3 <- simulate_adtte3()
  adtte3$STRAT1[adtte3$TRT01P == "High dose"] <- NA

  expect_snapshot(
    res <- censored_logrank_test(
      adtte3,
      AVAL,
      CNSR == 0,
      TRT01P,
      strata = STRAT1
    )
  )
  expect_equal(tidy(res)$group1, "Low dose")

  expect_no_warning(
    censored_logrank_test(
      adtte3[adtte3$TRT01P != "High dose", ],
      AVAL,
      CNSR == 0,
      TRT01P,
      strata = STRAT1
    )
  )
})

test_that("censored_logrank_test() errors if the reference arm has no complete rows", {
  skip_if_not_installed("survival")
  adtte3 <- simulate_adtte3()
  adtte3$STRAT1[adtte3$TRT01P == "Control"] <- NA

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte3, AVAL, CNSR == 0, TRT01P, strata = STRAT1)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      adtte3,
      AVAL,
      CNSR == 0,
      TRT01P,
      strata = STRAT1,
      reference_level = "Control"
    )
  )
})

test_that("censored_logrank_test() returns NA if a test can't be computed", {
  skip_if_not_installed("survival")
  no_events <- simulate_adtte()
  no_events$CNSR <- 1
  expect_snapshot(
    res <- censored_logrank_test(no_events, AVAL, CNSR == 0, TRT01P)
  )
  expect_identical(tidy(res)$statistic, NA_real_)
  expect_identical(tidy(res)$parameter, NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)

  no_events3 <- simulate_adtte3()
  no_events3$CNSR <- 1
  expect_snapshot(
    res <- censored_logrank_test(
      no_events3,
      AVAL,
      CNSR == 0,
      TRT01P,
      method = "global"
    )
  )
  expect_identical(tidy(res)$statistic, NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)

  # All Control patients are censored before the first event.
  no_overlap <- simulate_adtte()
  is_control <- no_overlap$TRT01P == "Control"
  no_overlap$AVAL[is_control] <- 1
  no_overlap$CNSR[is_control] <- 1
  no_overlap$AVAL[!is_control] <- no_overlap$AVAL[!is_control] + 1
  expect_snapshot(
    res <- censored_logrank_test(no_overlap, AVAL, CNSR == 0, TRT01P)
  )
  expect_identical(tidy(res)$statistic, NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)
})

test_that("censored_logrank_test() ignores the global na.action option", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  adtte$AVAL[1] <- NA
  rlang::local_options(na.action = "na.fail")

  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  expect_equal(res$data_characteristics$missing, 1L)
  expect_equal(
    tidy(res),
    tidy(censored_logrank_test(adtte[-1, ], AVAL, CNSR == 0, TRT01P))
  )
})

test_that("censored_logrank_test() errors on missing values with `na_rm = FALSE`", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  adtte$AVAL[1] <- NA
  adtte$TRT01P[2:3] <- NA
  adtte$STRAT2[4] <- NA

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, na_rm = FALSE)
  )
  expect_no_error(
    censored_logrank_test(
      adtte[-(1:3), ],
      AVAL,
      CNSR == 0,
      TRT01P,
      na_rm = FALSE
    )
  )
})

test_that("censored_logrank_test() accepts the event codes of `Surv()`", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  adtte$EVENT01 <- as.numeric(adtte$CNSR == 0)
  adtte$EVENT12 <- adtte$EVENT01 + 1
  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  res_01 <- censored_logrank_test(adtte, AVAL, EVENT01, TRT01P)
  res_12 <- censored_logrank_test(adtte, AVAL, EVENT12, TRT01P)

  expect_equal(tidy(res_01), tidy(res))
  expect_equal(tidy(res_12), tidy(res))
  expect_equal(res_12$data_characteristics, res$data_characteristics)
})

test_that("censored_logrank_test() warns when `event` is `CNSR`", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  adtte$CNSR <- as.numeric(adtte$CNSR > 0)

  expect_snapshot(res <- censored_logrank_test(adtte, AVAL, CNSR, TRT01P))
})

test_that("censored_logrank_test() validates inputs", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(as.list(adtte), AVAL, CNSR == 0, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, as.character(AVAL), CNSR == 0, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL - 1000, CNSR == 0, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL / 0, CNSR == 0, TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL, as.character(CNSR), TRT01P)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL, CNSR == 0, AVAL)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, strata = AVAL)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL, CNSR == 0, c(TRT01P, TRT01P))
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      adtte[adtte$TRT01P == "Control", ],
      AVAL,
      CNSR == 0,
      TRT01P
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      adtte,
      AVAL,
      CNSR == 0,
      TRT01P,
      reference_level = "Placebo"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      adtte,
      AVAL,
      CNSR == 0,
      TRT01P,
      alternative = "two.sided"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, weights = "gehan")
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, method = "all")
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      adtte,
      AVAL,
      CNSR == 0,
      TRT01P,
      method = "global",
      alternative = "lesser"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      adtte,
      AVAL,
      CNSR == 0,
      TRT01P,
      method = "global",
      reference_level = "Control"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, na_rm = "yes")
  )
})

test_that("censored_logrank_test() print method", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  expect_snapshot(
    res <- print(censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P))
  )
  expect_s3_class(res, "censored_logrank_test")

  adtte$AVAL[1:2] <- NA
  expect_snapshot(
    print(censored_logrank_test(
      adtte,
      AVAL,
      CNSR == 0,
      TRT01P,
      strata = STRAT1,
      alternative = "lesser",
      weights = "peto_peto"
    ))
  )
})

test_that("censored_logrank_test() print method for the global test", {
  skip_if_not_installed("survival")
  adtte3 <- simulate_adtte3()
  expect_snapshot(
    print(censored_logrank_test(
      adtte3,
      AVAL,
      CNSR == 0,
      TRT01P,
      strata = STRAT1,
      method = "global"
    ))
  )
})

test_that("censored_logrank_test() shows R and SAS code", {
  skip_if_not_installed("survival")
  adtte <- simulate_adtte()
  adtte$EVENT <- adtte$CNSR == 0

  expect_snapshot(translate(censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P
  )))
  expect_snapshot(translate(censored_logrank_test(adtte, AVAL, EVENT, TRT01P)))
  adtte$STATUS <- ifelse(adtte$CNSR == 0, 2, 1)
  expect_snapshot(translate(censored_logrank_test(adtte, AVAL, STATUS, TRT01P)))
  expect_snapshot(
    translate(censored_logrank_test(
      adtte,
      AVAL / 30,
      CNSR == 0,
      TRT01P,
      strata = c(STRAT1, STRAT2),
      weights = "peto_peto"
    ))
  )

  adtte3 <- simulate_adtte3()
  expect_snapshot(
    translate(censored_logrank_test(
      adtte3,
      AVAL,
      CNSR == 0,
      TRT01P,
      strata = STRAT1
    ))
  )
  expect_snapshot(
    translate(censored_logrank_test(
      adtte3,
      AVAL,
      CNSR == 0,
      TRT01P,
      strata = STRAT1,
      method = "global"
    ))
  )
})
