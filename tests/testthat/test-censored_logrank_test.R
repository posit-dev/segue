test_that("censored_logrank_test() matches survdiff() for two arms", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  res <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
  )
  fit <- survival::survdiff(
    survival::Surv(time, event) ~ group,
    data = glioma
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
  glioma <- glioma_data()
  res <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
    strata = c(histology, sex),
  )
  fit <- survival::survdiff(
    survival::Surv(time, event) ~ group +
      survival::strata(histology, sex),
    data = glioma
  )

  expect_equal(unname(tidy(res)$statistic), fit$chisq)
  expect_equal(tidy(res)$p.value, fit$pvalue)
  expect_equal(tidy(res)$method, "Stratified log-rank test")

  lesser <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
    strata = c(histology, sex),
    alternative = "lesser"
  )
  expect_equal(
    unname(tidy(lesser)$statistic),
    sum(fit$obs[2, ] - fit$exp[2, ]) / sqrt(fit$var[2, 2])
  )
  expect_equal(res$options$strata, c("histology", "sex"))
  expect_equal(
    res$code$r,
    list(quote(
      survival::survdiff(
        Surv(time, event) ~ group + strata(histology, sex),
        data = data,
        rho = 0
      )
    ))
  )
})

test_that("censored_logrank_test() selects strata with tidyselect", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  res_c <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
    strata = c(histology, sex)
  )
  res_helper <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
    strata = all_of(c("histology", "sex"))
  )

  expect_equal(tidy(res_helper), tidy(res_c))
  expect_equal(res_helper$options$strata, c("histology", "sex"))
})

test_that("censored_logrank_test() computes one-sided p-values from z", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  fit <- survival::survdiff(
    survival::Surv(time, event) ~ group,
    data = glioma
  )
  lesser <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
    alternative = "lesser"
  )
  greater <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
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
  glioma <- glioma_data()
  res <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
  )
  res_flipped <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
    reference_level = "RIT"
  )

  expect_equal(tidy(res_flipped), tidy(res))
  expect_equal(res_flipped$options$reference_level, "RIT")

  res$options$alternative <- "lesser"
  res_flipped$options$alternative <- "lesser"
  expect_equal(
    unname(tidy(res_flipped)$statistic),
    -unname(tidy(res)$statistic)
  )
})

test_that("censored_logrank_test() matches survdiff(rho = 1) for peto_peto", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  res <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
    weights = "peto_peto"
  )
  fit <- survival::survdiff(
    survival::Surv(time, event) ~ group,
    data = glioma,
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
        Surv(time, event) ~ group,
        data = data,
        rho = 1
      )
    ))
  )
})

test_that("censored_logrank_test() runs one test of all arms", {
  skip_if_not_installed("survival", "3.8-0")
  colon <- colon_data()
  res <- censored_logrank_test(
    time,
    event = status,
    group = rx,
    data = colon,
    strata = sex
  )
  fit <- survival::survdiff(
    survival::Surv(time, status) ~ rx + survival::strata(sex),
    data = colon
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
      Surv(time, status) ~ rx + strata(sex),
      data = data,
      rho = 0
    )))
  )
  expect_null(res$code$sas[[1]]$where)
})

test_that("alt_tidy_survdiff() gives one row for the chi-square test", {
  skip_if_not_installed("survival", "3.8-0")
  colon <- colon_data()
  fit <- survival::survdiff(
    survival::Surv(time, status) ~ rx,
    data = colon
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

  colon$status <- 0L
  no_events <- suppressWarnings(survival::survdiff(
    survival::Surv(time, status) ~ rx,
    data = colon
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
  glioma <- glioma_data()
  one_sample <- function(rate) {
    glioma$expected <- exp(-rate * glioma$time)
    survival::survdiff(
      survival::Surv(time, event) ~ offset(expected),
      data = glioma
    )
  }
  fewer <- one_sample(0.05)
  more <- one_sample(0.01)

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
  colon <- colon_data()
  first_event <- min(colon$time[colon$status == 1])
  treated <- colon$rx != "Obs"
  colon$time[treated] <- first_event / 2
  colon$status[treated] <- 0L
  fit <- survival::survdiff(
    survival::Surv(time, status) ~ rx,
    data = colon
  )
  res <- alt_tidy_survdiff(fit, "Log-rank test")

  expect_equal(printed_survdiff_test(fit)$df, 0)
  expect_identical(unname(res$statistic), NA_real_)
  expect_identical(unname(res$parameter), NA_real_)
  expect_identical(res$p.value, NA_real_)
})

test_that("censored_logrank_test() matches survdiff() with and without strata", {
  skip_if_not_installed("survival", "3.8-0")
  datasets <- list(
    glioma = list(
      data = glioma_data(),
      event = "event",
      group = "group",
      strata = list(character(), "histology", c("histology", "sex"))
    ),
    colon = list(
      data = colon_data(),
      event = "status",
      group = "rx",
      strata = list(character(), "sex", c("sex", "differ"))
    )
  )
  rhos <- c(log_rank = 0, peto_peto = 1)
  for (name in names(datasets)) {
    dataset <- datasets[[name]]
    two_arms <- nlevels(dataset$data[[dataset$group]]) == 2
    for (strata in dataset$strata) {
      for (weights in names(rhos)) {
        case <- paste(name, "strata:", toString(strata), weights)
        terms <- dataset$group
        if (length(strata) > 0) {
          terms <- c(terms, paste0("survival::strata(", toString(strata), ")"))
        }
        formula <- stats::reformulate(
          terms,
          response = as.call(list(
            quote(survival::Surv),
            quote(time),
            as.name(dataset$event)
          ))
        )
        complete <- dataset$data[
          stats::complete.cases(dataset$data[c(
            "time",
            dataset$event,
            dataset$group,
            strata
          )]),
        ]
        fit <- survival::survdiff(
          formula,
          data = complete,
          rho = rhos[[weights]]
        )
        printed <- printed_survdiff_test(fit)
        res <- censored_logrank_test(
          time,
          event = tidyselect::all_of(dataset$event),
          group = tidyselect::all_of(dataset$group),
          data = dataset$data,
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

        if (two_arms) {
          # With strata, `obs` and `exp` have one column per stratum.
          o_minus_e <- sum(as.matrix(fit$obs - fit$exp)[2, ])
          z <- o_minus_e / sqrt(fit$var[2, 2])
          greater <- censored_logrank_test(
            time,
            event = tidyselect::all_of(dataset$event),
            group = tidyselect::all_of(dataset$group),
            data = dataset$data,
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
  glioma <- glioma_data()
  glioma$group <- factor(glioma$group, levels = c("RIT", "Control"))
  res <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
  )

  expect_equal(res$options$reference_level, "RIT")
})

test_that("censored_logrank_test() returns a segue object", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  res <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma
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
  expect_equal(res$data_characteristics$total, 37L)
  expect_equal(
    res$data_characteristics$events,
    c(
      Control = sum(glioma$event[glioma$group == "Control"]),
      RIT = sum(glioma$event[glioma$group == "RIT"])
    )
  )
  expect_equal(
    res$code$r,
    list(quote(
      survival::survdiff(
        Surv(time, event) ~ group,
        data = data,
        rho = 0
      )
    ))
  )
  expect_equal(res$results[[1]]$call, res$code$r[[1]])
})

test_that("censored_logrank_test() drops and counts missing values", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  glioma$time[1] <- NA
  glioma$event[2] <- NA
  glioma$group[3] <- NA
  glioma$histology[4] <- NA
  glioma$sex[5] <- NA
  complete <- glioma[-(1:4), ]

  res <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma,
    strata = histology
  )
  res_complete <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = complete,
    strata = histology
  )

  expect_equal(tidy(res), tidy(res_complete))
  expect_equal(res$data_characteristics$missing, 4L)
  expect_equal(res$data_characteristics$total, 33L)
  expect_equal(
    res$data_characteristics$events,
    res_complete$data_characteristics$events
  )

  res_unstratified <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma
  )
  expect_equal(res_unstratified$data_characteristics$missing, 3L)
})

test_that("censored_logrank_test() drops the missing values of real data", {
  skip_if_not_installed("survival", "3.8-0")
  colon <- colon_data()
  res <- censored_logrank_test(
    time,
    event = status,
    group = rx,
    data = colon,
    strata = differ
  )
  fit <- survival::survdiff(
    survival::Surv(time, status) ~ rx + survival::strata(differ),
    data = colon
  )

  expect_equal(res$data_characteristics$missing, sum(is.na(colon$differ)))
  expect_equal(res$data_characteristics$total, sum(!is.na(colon$differ)))
  expect_equal(unname(tidy(res)$statistic), fit$chisq)
})

test_that("censored_logrank_test() warns about arms without complete rows", {
  skip_if_not_installed("survival", "3.8-0")
  colon <- colon_data()
  colon$sex[colon$rx == "Lev+5FU"] <- NA

  expect_snapshot(
    res <- censored_logrank_test(
      time,
      event = status,
      group = rx,
      data = colon,
      strata = sex
    )
  )
  expect_equal(unname(tidy(res)$parameter), 1)

  expect_no_warning(
    censored_logrank_test(
      time,
      event = status,
      group = rx,
      data = colon[colon$rx != "Lev+5FU", ],
      strata = sex
    )
  )
})

test_that("censored_logrank_test() uses the first arm with complete rows as the default reference", {
  skip_if_not_installed("survival", "3.8-0")
  colon <- colon_data()
  colon$sex[colon$rx == "Obs"] <- NA

  expect_snapshot(
    res <- censored_logrank_test(
      time,
      event = status,
      group = rx,
      data = colon,
      strata = sex
    )
  )
  expect_equal(res$options$reference_level, "Lev")

  lesser <- suppressWarnings(censored_logrank_test(
    time,
    event = status,
    group = rx,
    data = colon,
    strata = sex,
    alternative = "lesser"
  ))
  expect_equal(tidy(lesser)$alternative, "less")
  expect_equal(unname(tidy(lesser)$statistic)^2, unname(tidy(res)$statistic))
})

test_that("censored_logrank_test() errors if the reference arm has no complete rows", {
  skip_if_not_installed("survival", "3.8-0")
  colon <- colon_data()
  colon$sex[colon$rx == "Obs"] <- NA

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = status,
      group = rx,
      data = colon,
      strata = sex,
      reference_level = "Obs"
    )
  )
})

test_that("censored_logrank_test() returns NA if a test can't be computed", {
  skip_if_not_installed("survival", "3.8-0")
  no_events <- glioma_data()
  no_events$event <- 0L
  expect_snapshot(
    res <- censored_logrank_test(
      time,
      event = event,
      group = group,
      data = no_events
    )
  )
  expect_identical(unname(tidy(res)$statistic), NA_real_)
  expect_identical(unname(tidy(res)$parameter), NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)

  no_events3 <- colon_data()
  no_events3$status <- 0L
  expect_snapshot(
    res <- censored_logrank_test(
      time,
      event = status,
      group = rx,
      data = no_events3
    )
  )
  expect_identical(unname(tidy(res)$statistic), NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)

  # All Control patients are censored before the first event.
  no_overlap <- glioma_data()
  is_control <- no_overlap$group == "Control"
  no_overlap$time[is_control] <- 1
  no_overlap$event[is_control] <- 0L
  no_overlap$time[!is_control] <- no_overlap$time[!is_control] + 1
  expect_snapshot(
    res <- censored_logrank_test(
      time,
      event = event,
      group = group,
      data = no_overlap
    )
  )
  expect_identical(unname(tidy(res)$statistic), NA_real_)
  expect_identical(tidy(res)$p.value, NA_real_)
})

test_that("censored_logrank_test() ignores the global na.action option", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  glioma$time[1] <- NA
  rlang::local_options(na.action = "na.fail")

  res <- censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma
  )
  expect_equal(res$data_characteristics$missing, 1L)
  expect_equal(
    tidy(res),
    tidy(censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma[-1, ]
    ))
  )
})

test_that("censored_logrank_test() errors on missing values with `na_rm = FALSE`", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  glioma$time[1] <- NA
  glioma$group[2:3] <- NA
  glioma$sex[4] <- NA

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma,
      na_rm = FALSE
    )
  )
  expect_no_error(
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma[-(1:3), ],
      na_rm = FALSE
    )
  )
})

test_that("censored_logrank_test() validates inputs", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  glioma$time_chr <- as.character(glioma$time)
  glioma$time_neg <- glioma$time - 100
  glioma$time_inf <- glioma$time / 0
  glioma$event_chr <- as.character(glioma$event)
  glioma$event_lgl <- glioma$event == 1
  glioma$event_half <- glioma$event / 2
  glioma$event_12 <- glioma$event + 1
  glioma$group_chr <- as.character(glioma$group)
  glioma$histology_chr <- as.character(glioma$histology)

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = as.list(glioma)
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      c(time, time_neg),
      event = event,
      group = group,
      data = glioma
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = NOT_A_COLUMN,
      group = group,
      data = glioma
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(time_chr, event = event, group = group, data = glioma)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(time_neg, event = event, group = group, data = glioma)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(time_inf, event = event, group = group, data = glioma)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(time, event = event_chr, group = group, data = glioma)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(time, event = event_lgl, group = group, data = glioma)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event_half,
      group = group,
      data = glioma
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(time, event = event_12, group = group, data = glioma)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(time, event = event, group = time, data = glioma)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = c(group, histology),
      data = glioma
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(time, event = event, group = group_chr, data = glioma)
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma,
      strata = time
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma,
      strata = histology_chr
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma[glioma$group == "Control", ]
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma,
      reference_level = "Placebo"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma,
      alternative = "two.sided"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma,
      weights = "gehan"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma,
      na_rm = "yes"
    )
  )
})

test_that("censored_logrank_test() allows one-sided tests and `reference_level` only with two arms", {
  skip_if_not_installed("survival", "3.8-0")
  colon <- colon_data()

  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = status,
      group = rx,
      data = colon,
      alternative = "lesser"
    )
  )
  expect_snapshot(
    error = TRUE,
    censored_logrank_test(
      time,
      event = status,
      group = rx,
      data = colon,
      reference_level = "Obs"
    )
  )
})

test_that("censored_logrank_test() print method", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()
  expect_snapshot(
    res <- print(censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma
    ))
  )
  expect_s3_class(res, "censored_logrank_test")

  glioma$time[1:2] <- NA
  expect_snapshot(
    print(censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma,
      strata = histology,
      alternative = "lesser",
      weights = "peto_peto"
    ))
  )
})

test_that("censored_logrank_test() print method for more than two arms", {
  skip_if_not_installed("survival", "3.8-0")
  colon <- colon_data()
  expect_snapshot(
    print(censored_logrank_test(
      time,
      event = status,
      group = rx,
      data = colon,
      strata = sex
    ))
  )
})

test_that("censored_logrank_test() shows R and SAS code", {
  skip_if_not_installed("survival", "3.8-0")
  glioma <- glioma_data()

  expect_snapshot(translate(censored_logrank_test(
    time,
    event = event,
    group = group,
    data = glioma
  )))
  expect_snapshot(
    translate(censored_logrank_test(
      time,
      event = event,
      group = group,
      data = glioma,
      strata = c(histology, sex),
      weights = "peto_peto"
    ))
  )

  colon <- colon_data()
  expect_snapshot(
    translate(censored_logrank_test(
      time,
      event = status,
      group = rx,
      data = colon,
      strata = sex
    ))
  )
})
