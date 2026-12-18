# coin::glioma: 37 patients with malignant glioma, two groups (`group`: Control
# and RIT), `histology` and `sex` as possible strata, and times in months.
# `event` is logical in coin, so it is converted to 0/1.
glioma_data <- function() {
  testthat::skip_if_not_installed("coin")
  glioma <- coin::glioma
  glioma$event <- as.integer(glioma$event)
  glioma
}

# The death records of survival::colon: 929 patients with colon cancer, three
# groups (`rx`: Obs, Lev, and Lev+5FU), `status` 0/1, times in days, and `sex`
# and `differ` (differentiation of the tumor, with 23 missing values) as
# factors.
colon_data <- function() {
  colon <- survival::colon[survival::colon$etype == 2, ]
  colon$sex <- factor(colon$sex, levels = 0:1, labels = c("Female", "Male"))
  colon$differ <- factor(
    colon$differ,
    levels = 1:3,
    labels = c("well", "moderate", "poor")
  )
  rownames(colon) <- NULL
  colon[c("time", "status", "rx", "sex", "differ")]
}

# `survdiff()` fits for many kinds of data: two, three, and six groups; with
# and without strata; weights rho = 0, 1, and 0.5; tied times; groups without
# expected events, overall or in one stratum; a group missing from a stratum;
# a small sample; and one-sample tests (with `offset()`) where fewer or more
# events happened than expected. `survdiff()` doesn't allow strata in
# one-sample tests.
survdiff_cases <- function() {
  glioma <- glioma_data()
  colon <- colon_data()
  aml <- survival::aml
  first_event <- min(colon$time[colon$status == 1])
  fit <- function(formula, data, rho = 0) {
    survival::survdiff(formula, data = data, rho = rho)
  }
  Surv <- survival::Surv
  strata <- survival::strata

  cases <- list()
  for (rho in c(0, 1, 0.5)) {
    cases[[paste("glioma, rho", rho)]] <-
      fit(Surv(time, event) ~ group, glioma, rho)
    cases[[paste("glioma, one stratum factor, rho", rho)]] <-
      fit(Surv(time, event) ~ group + strata(histology), glioma, rho)
    cases[[paste("glioma, two strata factors, rho", rho)]] <-
      fit(Surv(time, event) ~ group + strata(histology, sex), glioma, rho)
    cases[[paste("colon, rho", rho)]] <-
      fit(Surv(time, status) ~ rx, colon, rho)
    cases[[paste("colon, stratified, rho", rho)]] <-
      fit(Surv(time, status) ~ rx + strata(sex), colon, rho)
    cases[[paste("aml, tied times in a small sample, rho", rho)]] <-
      fit(Surv(time, status) ~ x, aml, rho)
  }

  six <- colon
  six$group <- interaction(six$rx, six$sex)
  cases[["six groups"]] <- fit(Surv(time, status) ~ group, six)

  no_expected <- colon
  lev_5fu <- no_expected$rx == "Lev+5FU"
  no_expected$time[lev_5fu] <- first_event / 2
  no_expected$status[lev_5fu] <- 0L
  cases[["group without expected events"]] <-
    fit(Surv(time, status) ~ rx, no_expected)
  cases[["group without expected events, stratified"]] <-
    fit(Surv(time, status) ~ rx + strata(sex), no_expected)

  one_stratum <- colon
  lev_5fu <- one_stratum$rx == "Lev+5FU" & one_stratum$sex == "Female"
  one_stratum$time[lev_5fu] <- first_event / 2
  one_stratum$status[lev_5fu] <- 0L
  cases[["group without expected events in one stratum"]] <-
    fit(Surv(time, status) ~ rx + strata(sex), one_stratum)

  missing_arm <- colon[!(colon$rx == "Lev+5FU" & colon$sex == "Female"), ]
  cases[["group missing from a stratum"]] <-
    fit(Surv(time, status) ~ rx + strata(sex), missing_arm)

  for (rho in c(0, 1, 0.5)) {
    for (rate in c(0.01, 0.05)) {
      one_sample <- glioma
      one_sample$expected <- exp(-rate * one_sample$time)
      cases[[paste("one sample, rate", rate, "rho", rho)]] <-
        fit(Surv(time, event) ~ offset(expected), one_sample, rho)
    }
  }
  aml$expected <- exp(-0.03 * aml$time)
  cases[["one sample, tied times"]] <-
    fit(Surv(time, status) ~ offset(expected), aml)
  cases
}

# What `print.survdiff()` reports for the test, read from its output: for one
# group the z statistic and the p-value, otherwise the degrees of freedom and
# the p-value.
printed_survdiff_test <- function(fit) {
  rlang::local_options(width = 500)
  out <- utils::capture.output(print(fit, digits = 15))
  if (length(fit$n) == 1) {
    values <- scan(text = out[length(out)], quiet = TRUE)
    return(list(z = values[3], p.value = values[4]))
  }
  test <- out[grepl("Chisq=", out)]
  list(
    df = as.numeric(sub(".* on +([0-9]+) +degrees.*", "\\1", test)),
    p.value = as.numeric(sub(".*p= *([^ ]+) *$", "\\1", test))
  )
}
