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

test_that("censored_logrank_test() returns a segue object", {
  adtte <- simulate_adtte()
  res <- censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P)

  expect_s3_class(res$results$fits[[1]], "survdiff")
  expect_equal(
    res$options,
    list(reference_level = "Control", strata = character())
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
        rho = 0
      )
    ))
  )
  expect_equal(res$results$fits[[1]]$call, res$code$r[[1]])
  expect_equal(tidy(res), res$results$tests)
})
