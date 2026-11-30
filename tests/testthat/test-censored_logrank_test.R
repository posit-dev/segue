test_that("censored_logrank_test() matches survdiff() for two arms", {
  adtte <- simulate_adtte()
  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  fit <- survival::survdiff(
    survival::Surv(AVAL, CNSR == 0) ~ TRT01P,
    data = adtte
  )

  expect_s3_class(res, c("censored_logrank_test", "segue_object"))
  expect_named(
    res$results$tests,
    c(
      "group",
      "reference_level",
      "o_minus_e",
      "variance",
      "statistic",
      "p.value"
    )
  )
  expect_equal(res$results$tests$group, "Experimental")
  expect_equal(res$results$tests$reference_level, "Control")
  expect_equal(res$results$tests$o_minus_e, fit$obs[2] - fit$exp[2])
  expect_equal(res$results$tests$variance, fit$var[2, 2])
  expect_equal(res$results$tests$statistic^2, fit$chisq)
  expect_identical(
    res$results$tests$p.value,
    2 * stats::pnorm(-abs(res$results$tests$statistic))
  )
  expect_equal(res$results$tests$p.value, fit$pvalue)
})

test_that("censored_logrank_test() supports the `.data` and `.env` pronouns", {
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

  expect_equal(res_pronouns$results$tests, res$results$tests)
})

test_that("censored_logrank_test() matches survdiff() with strata", {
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
    res$results$tests$o_minus_e,
    sum(fit$obs[2, ] - fit$exp[2, ])
  )
  expect_equal(res$results$tests$variance, fit$var[2, 2])
  expect_equal(res$results$tests$statistic^2, fit$chisq)
  expect_equal(res$results$tests$p.value, fit$pvalue)
  expect_equal(res$options$strata, c("STRAT1", "STRAT2"))
  expect_equal(
    res$code$r,
    list(quote(
      survival::survdiff(
        Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1, STRAT2),
        data = adtte,
        na.action = stats::na.omit,
        rho = 0
      )
    ))
  )
})

test_that("censored_logrank_test() selects strata with tidyselect", {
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

  expect_equal(res_helper$results$tests, res_c$results$tests)
  expect_equal(res_helper$options$strata, c("STRAT1", "STRAT2"))
})

test_that("censored_logrank_test() computes one-sided p-values from z", {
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
  z <- two_sided$results$tests$statistic

  expect_identical(lesser$results$tests$statistic, z)
  expect_identical(lesser$results$tests$p.value, stats::pnorm(z))
  expect_identical(
    greater$results$tests$p.value,
    stats::pnorm(z, lower.tail = FALSE)
  )
  expect_equal(lesser$options$alternative, "lesser")
  expect_equal(greater$options$alternative, "greater")
})

test_that("censored_logrank_test() compares against `reference_level`", {
  adtte <- simulate_adtte()
  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  res_flipped <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
    reference_level = "Experimental"
  )

  expect_equal(res_flipped$results$tests$group, "Control")
  expect_equal(res_flipped$results$tests$reference_level, "Experimental")
  expect_equal(
    res_flipped$results$tests$o_minus_e,
    -res$results$tests$o_minus_e
  )
  expect_equal(
    res_flipped$results$tests$statistic,
    -res$results$tests$statistic
  )
  expect_equal(res_flipped$results$tests$p.value, res$results$tests$p.value)
  expect_equal(res_flipped$options$reference_level, "Experimental")
})

test_that("censored_logrank_test() matches survdiff(rho = 1) for peto_peto", {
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

  expect_equal(res$results$tests$o_minus_e, fit$obs[2] - fit$exp[2])
  expect_equal(res$results$tests$variance, fit$var[2, 2])
  expect_equal(res$results$tests$p.value, fit$pvalue)
  expect_equal(res$options$weights, "peto_peto")
  expect_equal(
    res$code$r,
    list(quote(
      survival::survdiff(
        Surv(AVAL, CNSR == 0) ~ TRT01P,
        data = adtte,
        na.action = stats::na.omit,
        rho = 1
      )
    ))
  )
})

test_that("censored_logrank_test() compares each arm against the reference", {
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

  expect_equal(res$results$tests$group, c("Low dose", "High dose"))
  expect_equal(res$results$tests$reference_level, c("Control", "Control"))
  expect_equal(
    res$results$tests$o_minus_e,
    c(
      sum(fit_low$obs[2, ] - fit_low$exp[2, ]),
      sum(fit_high$obs[2, ] - fit_high$exp[2, ])
    )
  )
  expect_equal(
    res$results$tests$p.value,
    c(fit_low$pvalue, fit_high$pvalue)
  )
  expect_length(res$results$fits, 2)
  expect_equal(
    res$code$r,
    list(
      quote(survival::survdiff(
        Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1),
        data = adtte3,
        subset = TRT01P %in% c("Control", "Low dose"),
        na.action = stats::na.omit,
        rho = 0
      )),
      quote(survival::survdiff(
        Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1),
        data = adtte3,
        subset = TRT01P %in% c("Control", "High dose"),
        na.action = stats::na.omit,
        rho = 0
      ))
    )
  )
})

test_that("censored_logrank_test() handles a reference arm that isn't first", {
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

  expect_equal(res$results$tests$group, c("Control", "High dose"))
  expect_equal(
    res$results$tests$o_minus_e[1],
    fit_control$obs[1] - fit_control$exp[1]
  )
  expect_equal(res$results$tests$p.value[1], fit_control$pvalue)
})

test_that("censored_logrank_test() returns a segue object", {
  adtte <- simulate_adtte()
  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)

  expect_s3_class(res$results$fits[[1]], "survdiff")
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
      Control = sum(adtte$CNSR[adtte$TRT01P == "Control"] == 0),
      Experimental = sum(adtte$CNSR[adtte$TRT01P == "Experimental"] == 0)
    )
  )
  expect_equal(
    res$code$r,
    list(quote(
      survival::survdiff(
        Surv(AVAL, CNSR == 0) ~ TRT01P,
        data = adtte,
        na.action = stats::na.omit,
        rho = 0
      )
    ))
  )
  expect_equal(res$results$fits[[1]]$call, res$code$r[[1]])
  expect_equal(tidy(res), res$results$tests)
})

test_that("censored_logrank_test() drops and counts missing values", {
  adtte <- simulate_adtte()
  adtte$AVAL[1] <- NA
  adtte$CNSR[2] <- NA
  adtte$TRT01P[3] <- NA
  adtte$STRAT1[4] <- NA
  complete <- adtte[-(1:4), ]

  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, strata = STRAT1)
  res_complete <- censored_logrank_test(
    complete,
    AVAL,
    CNSR == 0,
    TRT01P,
    strata = STRAT1
  )

  expect_equal(res$results$tests, res_complete$results$tests)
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
  expect_equal(res$results$tests$group, "Low dose")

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
  no_events <- simulate_adtte()
  no_events$CNSR <- 1
  expect_snapshot(
    res <- censored_logrank_test(no_events, AVAL, CNSR == 0, TRT01P)
  )
  expect_identical(res$results$tests$statistic, NA_real_)
  expect_identical(res$results$tests$p.value, NA_real_)

  # All Control patients are censored before the first event.
  no_overlap <- simulate_adtte()
  is_control <- no_overlap$TRT01P == "Control"
  no_overlap$AVAL[is_control] <- 1
  no_overlap$CNSR[is_control] <- 1
  no_overlap$AVAL[!is_control] <- no_overlap$AVAL[!is_control] + 1
  expect_snapshot(
    res <- censored_logrank_test(no_overlap, AVAL, CNSR == 0, TRT01P)
  )
  expect_identical(res$results$tests$statistic, NA_real_)
  expect_identical(res$results$tests$p.value, NA_real_)
})

test_that("censored_logrank_test() ignores the global na.action option", {
  adtte <- simulate_adtte()
  adtte$AVAL[1] <- NA
  rlang::local_options(na.action = "na.fail")

  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)
  expect_equal(res$data_characteristics$missing, 1L)
  expect_equal(
    res$results$tests,
    censored_logrank_test(adtte[-1, ], AVAL, CNSR == 0, TRT01P)$results$tests
  )
})

test_that("censored_logrank_test() passes `na_action` on", {
  adtte <- simulate_adtte()
  res <- censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P,
    na_action = stats::na.fail
  )
  expect_equal(
    res$code$r[[1]]$na.action,
    quote(stats::na.fail)
  )

  adtte$AVAL[1] <- NA
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      adtte,
      AVAL,
      CNSR == 0,
      TRT01P,
      na_action = stats::na.fail
    )
  )
})

test_that("censored_logrank_test() validates inputs", {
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
    censored_logrank_test(adtte, AVAL, CNSR, TRT01P)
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
    censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, na_action = "omit")
  )
})

test_that("censored_logrank_test() print method", {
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

test_that("censored_logrank_test() shows R and SAS code", {
  adtte <- simulate_adtte()
  adtte$EVENT <- adtte$CNSR == 0

  expect_snapshot(translate(censored_logrank_test(
    adtte,
    AVAL,
    CNSR == 0,
    TRT01P
  )))
  expect_snapshot(translate(censored_logrank_test(adtte, AVAL, EVENT, TRT01P)))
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
})
