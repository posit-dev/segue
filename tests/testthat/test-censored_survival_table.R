test_that("censored_survival_table() selects columns", {
  skip_if_not_installed("survival")
  dat <- surv_test_data()

  res <- censored_survival_table(time, event = status, data = dat)
  expect_s3_class(res, c("censored_survival_table", "segue_object"))
  expect_equal(res$options$time, "time")
  expect_equal(res$options$event, "status")
  expect_equal(res$options$group, character(0))
  expect_equal(res$options$method, "survival")

  res <- censored_survival_table(
    c(lower, upper),
    event = status,
    group = c(arm, site),
    data = surv_interval_test_data(),
    method = "survival_sas"
  )
  expect_equal(res$options$time, c("lower", "upper"))
  expect_equal(res$options$group, c("arm", "site"))
  expect_equal(res$options$method, "survival_sas")
})

test_that("censored_survival_table() validates arguments", {
  skip_if_not_installed("survival")
  dat <- surv_test_data()

  expect_snapshot(error = TRUE, {
    censored_survival_table(time, event = status, data = as.list(dat))
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(time, event = status, data = dat, method = "km")
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(c(start, time, x), event = status, data = dat)
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(time, event = c(status, x), data = dat)
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(c(time, arm), event = status, data = dat)
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(time, event = arm, data = dat)
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(time, event = x, data = dat)
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(time, event = status, group = x, data = dat)
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(
      time,
      event = status,
      group = arm,
      data = transform(dat, arm = as.character(arm))
    )
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(
      time,
      event = status,
      data = transform(dat, time = -time)
    )
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(time, event = status, data = dat, na_rm = "no")
  })
})

test_that("surv_fit_formula() builds the survfit formula", {
  expect_equal(
    surv_fit_formula("time", "status"),
    quote(survival::Surv(time = time, event = status) ~ 1)
  )
  expect_equal(
    surv_fit_formula(c("start", "time"), "status", "arm", type = "interval"),
    quote(
      survival::Surv(
        time = start,
        event = status,
        time2 = time,
        type = "interval"
      ) ~
        arm
    )
  )
  expect_equal(
    surv_fit_formula("time", "status", c("arm", "site", "my var")),
    quote(survival::Surv(time = time, event = status) ~ arm + site + `my var`)
  )
  expect_equal(
    surv_fit_formula("time", "status", type = "left"),
    quote(survival::Surv(time = time, event = status, type = "left") ~ 1)
  )
})

test_that("surv_fit_formula() works with survfit()", {
  skip_if_not_installed("survival")
  dat <- surv_test_data()

  fml <- rlang::eval_bare(surv_fit_formula("time", "status", c("arm", "site")))
  fit <- survival::survfit(fml, data = dat)
  expected <- survival::survfit(
    survival::Surv(time, status) ~ arm + site,
    data = dat
  )
  expect_equal(fit$surv, expected$surv)
  expect_equal(fit$strata, expected$strata)

  int_dat <- surv_interval_test_data()
  fml <- rlang::eval_bare(
    surv_fit_formula(c("lower", "upper"), "status", type = "interval")
  )
  fit <- survival::survfit(fml, data = int_dat)
  expected <- survival::survfit(
    survival::Surv(lower, upper, status, type = "interval") ~ 1,
    data = int_dat
  )
  expect_equal(fit$surv, expected$surv)
  expect_equal(fit$time, expected$time)
})

test_that("strata_to_columns() breaks out the strata variables", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()
  fit <- survival::survdiff(
    survival::Surv(time, status) ~ lbl + site + arm,
    data = dat
  )
  tidy_res <- dplyr::tibble(
    strata = names(fit$n),
    N = as.numeric(fit$n),
    obs = fit$obs,
    exp = fit$exp
  )

  res <- strata_to_columns(tidy_res, dat[0, ], c("lbl", "site", "arm"))
  expected <- unique(dat[c("lbl", "site", "arm")])
  expected <- expected[order(expected$lbl, expected$site, expected$arm), ]
  rownames(expected) <- NULL

  expect_named(res, c("lbl", "site", "arm", "N", "obs", "exp"))
  expect_equal(as.data.frame(res[c("lbl", "site", "arm")]), expected)
  expect_equal(res$obs, tidy_res$obs)
})

test_that("strata_to_columns() removes padding from factors", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()
  fit <- survival::survfit(
    survival::Surv(time, status) ~ lbl + site,
    data = dat
  )
  tidy_res <- broom::tidy(fit)

  res <- strata_to_columns(tidy_res, dat[0, ], c("lbl", "site"))
  expect_equal(nrow(res), nrow(tidy_res))
  expect_equal(res$time, tidy_res$time)
  expect_equal(levels(res$site), c("s2", "site one"))
  expect_setequal(as.character(res$site), c("s2", "site one"))
})

test_that("strata_to_columns() keeps character strata columns as character", {
  ptype <- data.frame(site = character(0))
  tidy_res <- dplyr::tibble(strata = c("site=s2", "site=site one"), N = 1:2)

  res <- strata_to_columns(tidy_res, ptype, "site")
  expect_equal(res$site, c("s2", "site one"))
  expect_equal(res$N, 1:2)
})

test_that("strata_to_columns() passes through results without strata", {
  skip_if_not_installed("survival")
  ptype <- surv_strata_test_data()[0, ]
  tidy_res <- dplyr::tibble(N = 8, obs = 6)

  expect_identical(strata_to_columns(tidy_res, ptype, character(0)), tidy_res)
  expect_identical(strata_to_columns(tidy_res, ptype, "lbl"), tidy_res)
})

test_that("strata_to_columns() errors with bad strata", {
  skip_if_not_installed("survival")
  ptype <- surv_strata_test_data()[0, ]

  tidy_res <- dplyr::tibble(strata = c("lbl=z, site=s2", "site=s2"), N = 1:2)
  expect_snapshot(error = TRUE, {
    strata_to_columns(tidy_res, ptype, c("lbl", "site"))
  })

  tidy_res <- dplyr::tibble(strata = c("site=s2", "site=s3"), N = 1:2)
  expect_snapshot(error = TRUE, strata_to_columns(tidy_res, ptype, "site"))

  tidy_res <- dplyr::tibble(strata = "time=5", N = 1)
  expect_snapshot(error = TRUE, strata_to_columns(tidy_res, ptype, "time"))
})

test_that("censored_survival_sas_code() writes Proc Lifetest code", {
  right <- list(
    time = "time",
    event = "status",
    group = character(0),
    type = "right"
  )
  right_grp <- right
  right_grp$group <- c("arm", "site")

  expect_snapshot({
    sas_code <- censored_survival_sas_code(list(), right)
    rlang::exec("sas_proc", !!!sas_code)
    sas_code <- censored_survival_sas_code(
      list(conf.type = "log-log", timefix = FALSE),
      right_grp
    )
    rlang::exec("sas_proc", !!!sas_code)
    sas_code <- censored_survival_sas_code(
      list(conf.type = "plain", conf.int = 0.9),
      right_grp
    )
    rlang::exec("sas_proc", !!!sas_code)
    sas_code <- censored_survival_sas_code(list(conf.type = "none"), right)
    rlang::exec("sas_proc", !!!sas_code)
  })
})

test_that("censored_survival_sas_code() writes Proc Iclifetest code", {
  interval <- list(
    time = c("lower", "upper"),
    event = "status",
    group = "arm",
    type = "interval"
  )
  left <- list(time = "time", event = "status", type = "left")

  expect_snapshot({
    sas_code <- censored_survival_sas_code(list(), interval)
    rlang::exec("sas_proc", !!!sas_code)
    sas_code <- censored_survival_sas_code(
      list(conf.type = "log-log", timefix = FALSE),
      interval[c("time", "event", "type")]
    )
    rlang::exec("sas_proc", !!!sas_code)
    sas_code <- censored_survival_sas_code(list(), left)
    rlang::exec("sas_proc", !!!sas_code)
  })
})

test_that("censored_survival_table() keeps a prototype of the data", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()
  dat$extra <- 1

  res <- censored_survival_table(time, event = status, group = arm, data = dat)
  expect_named(
    res,
    c("code", "results", "options", "data_characteristics", "ptype")
  )
  expect_equal(res$ptype, dat[0, c("time", "status", "arm")])
  expect_named(res$data_characteristics, c("missing", "total", "censored"))
})

test_that("censored_survival_table() saves the SAS code", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()

  res <- censored_survival_table(time, event = status, group = arm, data = dat)
  expect_equal(
    res$code$sas[[1]],
    list(
      proc = "lifetest",
      options = c(conftype = "log"),
      time = "&time*&censor(0)",
      strata = "&group"
    )
  )

  res <- censored_survival_table(
    time,
    event = status,
    data = dat,
    method = "survival_sas"
  )
  expect_equal(
    res$code$sas[[1]],
    list(proc = "lifetest", time = "&time*&censor(0)")
  )
})

test_that("censored_survival_table() prints to stdout only", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()
  dat$time[1] <- NA

  res <- censored_survival_table(time, event = status, group = arm, data = dat)
  expect_no_message(capture.output(print(res)))
  expect_snapshot(print(res))
})

test_that("censored_survival_table() passes `...` to survfit()", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()

  res <- censored_survival_table(
    time,
    event = status,
    data = dat,
    conf.int = 0.9,
    conf.type = "plain"
  )
  expect_equal(res$results[[1]]$conf.int, 0.9)
  expect_equal(res$results[[1]]$conf.type, "plain")
  expect_equal(res$code$r[[1]]$conf.int, 0.9)
  expect_equal(res$code$sas[[1]]$options, c(conftype = "linear", alpha = "0.1"))

  res <- censored_survival_table(
    time,
    event = status,
    data = dat,
    conf.int = 0.9,
    method = "survival_sas"
  )
  expect_equal(res$results[[1]]$conf.type, "log-log")
  expect_equal(res$results[[1]]$conf.int, 0.9)
  expect_equal(res$code$sas[[1]]$options, c(alpha = "0.1"))
})

test_that("check_survfit_dots() allows survfit() options", {
  expect_null(check_survfit_dots(list(), "survival"))
  expect_null(
    check_survfit_dots(
      list(conf.int = 0.9, conf.type = "none", se.fit = FALSE, stype = 2),
      "survival"
    )
  )
  expect_null(
    check_survfit_dots(
      list(conf.type = "log-log", timefix = FALSE, conf.int = 0.8),
      "survival_sas"
    )
  )
  expect_null(
    check_survfit_dots(
      list(stype = 1L, conf.lower = "usual", se.fit = TRUE),
      "survival_sas"
    )
  )
  expect_null(
    check_survfit_dots(
      list(stype = 2, conf.lower = "peto", start.time = 1),
      "survival"
    )
  )
})

test_that("check_survfit_dots() errors with bad options", {
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(0.9), "survival")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(conf.int = 0.9, conf.int = 0.8), "survival")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(weights = 1, subset = 2), "survival")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(foo = 1), "survival")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(conf.type = "loglog"), "survival")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(conf.int = "a"), "survival")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(conf.int = 1), "survival")
  })
})

test_that("check_survfit_dots() errors with options that contradict SAS", {
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(conf.type = "log"), "survival_sas")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(timefix = TRUE), "survival_sas")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(stype = 2), "survival_sas")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(conf.lower = "modified"), "survival_sas")
  })
  expect_snapshot(error = TRUE, {
    check_survfit_dots(list(start.time = 1), "survival_sas")
  })
})

test_that("censored_survival_table() checks `...`", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()

  expect_snapshot(error = TRUE, {
    censored_survival_table(time, event = status, data = dat, weights = time)
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(
      time,
      event = status,
      data = dat,
      conf.type = "plain",
      method = "survival_sas"
    )
  })

  res <- censored_survival_table(
    time,
    event = status,
    data = dat,
    conf.type = "log-log",
    timefix = FALSE,
    method = "survival_sas"
  )
  expect_equal(res$results[[1]]$conf.type, "log-log")
})

test_that("censored_survival_table() counts censored samples", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()

  res <- censored_survival_table(time, event = status, data = dat)
  expect_equal(res$data_characteristics$censored, sum(dat$status == 0))

  res <- censored_survival_table(time, event = status, group = arm, data = dat)
  expect_equal(res$data_characteristics$censored, sum(dat$status == 0))
})

test_that("censored_survival_table() works with uncensored data", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()
  dat$status <- 1

  res <- censored_survival_table(time, event = status, data = dat)
  expected <- survival::survfit(survival::Surv(time, status) ~ 1, data = dat)
  expect_equal(res$results[[1]]$surv, expected$surv)
  expect_equal(res$data_characteristics$censored, 0)
  expect_equal(res$data_characteristics$total, nrow(dat))
  expect_equal(res$data_characteristics$missing, 0)

  tidy_res <- tidy(res)
  expect_identical(tidy_res, broom::tidy(res$results[[1]]))
  expect_all_equal(tidy_res$n.censor, 0)
})

test_that("censored_survival_table() works with right-censored data", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()

  res <- censored_survival_table(time, event = status, group = arm, data = dat)
  expected <- survival::survfit(
    survival::Surv(time, status) ~ arm,
    data = dat
  )
  expect_equal(res$results[[1]]$surv, expected$surv)
  expect_equal(res$data_characteristics$censored, sum(dat$status == 0))

  tidy_res <- tidy(res)
  expected_tidy <- broom::tidy(expected)
  expect_named(tidy_res, c("arm", setdiff(names(expected_tidy), "strata")))
  expect_equal(nrow(tidy_res), nrow(expected_tidy))
  expect_setequal(tidy_res$arm, unique(dat$arm))
  expect_equal(tidy_res$estimate, expected_tidy$estimate)
})

test_that("censored_survival_table() works with left-censored data", {
  skip_if_not_installed("survival")
  dat <- surv_left_test_data()

  res <- censored_survival_table(
    time,
    event = status,
    data = dat,
    type = "left"
  )
  expected <- survival::survfit(
    survival::Surv(time, status, type = "left") ~ 1,
    data = dat
  )
  expect_equal(res$results[[1]]$time, expected$time)
  expect_equal(res$results[[1]]$surv, expected$surv)
  expect_equal(res$options$type, "left")
  expect_equal(res$data_characteristics$censored, sum(dat$status == 0))
  expect_equal(res$code$sas[[1]]$proc, "iclifetest")
  r_code <- paste(rlang::expr_deparse(res$code$r[[1]]), collapse = " ")
  expect_match(r_code, 'type = "left"', fixed = TRUE)
  expect_equal(capture.output(print(res))[1], "Turnbull Curves")

  res <- censored_survival_table(
    time,
    event = status,
    group = arm,
    data = dat,
    type = "left"
  )
  tidy_res <- tidy(res)
  expect_named(
    tidy_res,
    c("arm", setdiff(names(broom::tidy(res$results[[1]])), "strata"))
  )
  expect_setequal(tidy_res$arm, c("a", "b"))
})

test_that("censored_survival_table() works with interval-censored data", {
  skip_if_not_installed("survival")
  dat <- surv_interval_test_data()

  res <- censored_survival_table(
    c(lower, upper),
    event = status,
    group = c(arm, site),
    data = dat
  )
  expected <- survival::survfit(
    survival::Surv(lower, upper, status, type = "interval") ~ arm + site,
    data = dat
  )
  expect_equal(res$results[[1]]$surv, expected$surv)
  expect_equal(res$code$sas[[1]]$proc, "iclifetest")
  expect_equal(res$code$sas[[1]]$strata, "&group")

  tidy_res <- tidy(res)
  expect_named(
    tidy_res,
    c("arm", "site", setdiff(names(broom::tidy(expected)), "strata"))
  )
  expect_equal(levels(tidy_res$site), levels(dat$site))
  expect_equal(tidy_res$estimate, broom::tidy(expected)$estimate)

  expect_snapshot(print(res))
})

test_that("censored_survival_table() validates `type`", {
  skip_if_not_installed("survival")
  dat <- surv_interval_test_data()

  expect_snapshot(error = TRUE, {
    censored_survival_table(lower, event = status, data = dat, type = "cure")
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(
      c(lower, upper),
      event = status,
      data = dat,
      type = "left"
    )
  })
  expect_snapshot(error = TRUE, {
    censored_survival_table(
      lower,
      event = status,
      data = dat,
      type = "interval"
    )
  })

  res <- censored_survival_table(
    c(lower, upper),
    event = status,
    data = dat,
    type = "interval"
  )
  expect_equal(res$options$type, "interval")
})

test_that("censored_survival_table() keeps rows with unneeded upper times", {
  skip_if_not_installed("survival")
  dat <- surv_interval_test_data()
  na_dat <- dat
  na_dat$upper[na_dat$status != 3] <- NA

  res <- censored_survival_table(c(lower, upper), event = status, data = na_dat)
  expected <- censored_survival_table(
    c(lower, upper),
    event = status,
    data = dat
  )
  expect_equal(res$data_characteristics$missing, 0)
  expect_equal(res$data_characteristics$total, nrow(dat))
  expect_equal(res$results[[1]]$surv, expected$results[[1]]$surv)

  na_dat$upper[1] <- NA
  res <- censored_survival_table(c(lower, upper), event = status, data = na_dat)
  expect_equal(res$data_characteristics$missing, 1)
  expect_equal(res$data_characteristics$total, nrow(dat) - 1)
})

test_that("censored_survival_table() removes rows with missing groups", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()
  dat$arm[2] <- NA

  res <- censored_survival_table(time, event = status, group = arm, data = dat)
  expect_equal(res$data_characteristics$missing, 1)
  expect_equal(res$data_characteristics$total, nrow(dat) - 1)
})

test_that("censored_survival_table() errors on missing values with `na_rm = FALSE`", {
  skip_if_not_installed("survival")
  dat <- surv_strata_test_data()
  dat$arm[2] <- NA
  dat$time[c(1, 3)] <- NA

  expect_snapshot(error = TRUE, {
    censored_survival_table(
      time,
      event = status,
      group = arm,
      data = dat,
      na_rm = FALSE
    )
  })

  int_dat <- surv_interval_test_data()
  int_dat$upper[int_dat$status != 3] <- NA
  res <- censored_survival_table(
    c(lower, upper),
    event = status,
    data = int_dat,
    na_rm = FALSE
  )
  expect_equal(res$data_characteristics$missing, 0)

  int_dat$upper[1] <- NA
  expect_snapshot(error = TRUE, {
    censored_survival_table(
      c(lower, upper),
      event = status,
      data = int_dat,
      na_rm = FALSE
    )
  })
})

test_that("censored_survival_table() counts censored rows for each type", {
  skip_if_not_installed("survival")

  dat <- surv_strata_test_data()
  dat$status_12 <- dat$status + 1
  res <- censored_survival_table(time, event = status_12, data = dat)
  expect_equal(res$data_characteristics$censored, sum(dat$status == 0))

  int_dat <- surv_interval_test_data()
  res <- censored_survival_table(
    c(lower, upper),
    event = status,
    data = int_dat
  )
  expect_equal(res$data_characteristics$censored, sum(int_dat$status != 1))
})
