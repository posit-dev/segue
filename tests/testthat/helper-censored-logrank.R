# Simulated two-arm trial with 300 patients: Control and Experimental (true
# hazard ratio 0.75), two stratification factors (STRAT1 with three regions,
# STRAT2 with ECOG 0/1, where ECOG 1 has a 1.5 times higher hazard), and times
# in whole days. EVENT is 1 for events and 0 for censoring. CNSR gives the
# reason: 0 for events, 1 for censoring at the data cutoff, and 2 for dropout.
# The SAS program in fixtures/censored-logrank/ reads CNSR.
simulate_trial <- function() {
  set.seed(14)
  n <- 300
  trial <- data.frame(
    USUBJID = sprintf("SIM-%04d", seq_len(n)),
    TRT01P = factor(
      rep(c("Control", "Experimental"), length.out = n),
      levels = c("Control", "Experimental")
    ),
    STRAT1 = factor(sample(
      c("Asia", "Europe", "North America"),
      n,
      replace = TRUE
    )),
    STRAT2 = factor(sample(c("ECOG 0", "ECOG 1"), n, replace = TRUE))
  )

  hazard <- 1 /
    300 *
    ifelse(trial$TRT01P == "Experimental", 0.75, 1) *
    ifelse(trial$STRAT2 == "ECOG 1", 1.5, 1)
  event_day <- ceiling(rexp(n, hazard))
  cutoff_day <- ceiling(runif(n, 90, 540))
  dropout_day <- ceiling(rexp(n, 1 / 1500))

  trial$AVAL <- pmin(event_day, cutoff_day, dropout_day)
  trial$CNSR <- ifelse(
    trial$AVAL == event_day,
    0,
    ifelse(trial$AVAL == cutoff_day, 1, 2)
  )
  trial$EVENT <- as.integer(trial$CNSR == 0)
  trial
}

# Simulated three-arm trial with 450 patients: Control, Low dose, and High dose
# (true hazard ratios 0.85 and 0.7 against Control), one stratification factor
# (STRAT1 with three regions), and times in whole days. EVENT is 1 for events
# and 0 for censoring at the data cutoff, and CNSR is the opposite.
simulate_trial3 <- function() {
  set.seed(15)
  n <- 450
  trial3 <- data.frame(
    TRT01P = factor(
      rep(c("Control", "Low dose", "High dose"), length.out = n),
      levels = c("Control", "Low dose", "High dose")
    ),
    STRAT1 = factor(sample(
      c("Asia", "Europe", "North America"),
      n,
      replace = TRUE
    ))
  )
  true_hr <- c(Control = 1, "Low dose" = 0.85, "High dose" = 0.7)
  event_day <- ceiling(rexp(n, true_hr[as.character(trial3$TRT01P)] / 300))
  cutoff_day <- ceiling(runif(n, 90, 540))
  trial3$AVAL <- pmin(event_day, cutoff_day)
  trial3$CNSR <- as.integer(event_day > cutoff_day)
  trial3$EVENT <- 1L - trial3$CNSR
  trial3
}

# `survdiff()` fits for many kinds of data: two, three, and nine groups; with
# and without strata; weights rho = 0, 1, and 0.5; tied times; groups without
# expected events, overall or in one stratum; a group missing from a stratum;
# a small sample; and one-sample tests (with `offset()`) where fewer or more
# events happened than expected. `survdiff()` doesn't allow strata in
# one-sample tests.
survdiff_cases <- function() {
  trial <- simulate_trial()
  trial3 <- simulate_trial3()
  first_event <- min(trial3$AVAL[trial3$EVENT == 1])
  fit <- function(formula, data, rho = 0) {
    survival::survdiff(formula, data = data, rho = rho)
  }
  Surv <- survival::Surv
  strata <- survival::strata

  cases <- list()
  for (rho in c(0, 1, 0.5)) {
    cases[[paste("two arms, rho", rho)]] <-
      fit(Surv(AVAL, EVENT) ~ TRT01P, trial, rho)
    cases[[paste("two arms, one stratum factor, rho", rho)]] <-
      fit(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1), trial, rho)
    cases[[paste("two arms, two strata factors, rho", rho)]] <-
      fit(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1, STRAT2), trial, rho)
    cases[[paste("three arms, rho", rho)]] <-
      fit(Surv(AVAL, EVENT) ~ TRT01P, trial3, rho)
    cases[[paste("three arms, stratified, rho", rho)]] <-
      fit(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1), trial3, rho)
  }

  nine <- trial3
  nine$GROUP <- interaction(nine$TRT01P, nine$STRAT1)
  cases[["nine groups"]] <- fit(Surv(AVAL, EVENT) ~ GROUP, nine)

  ties <- trial
  ties$AVAL <- ceiling(ties$AVAL / 30)
  cases[["tied times"]] <- fit(Surv(AVAL, EVENT) ~ TRT01P, ties)
  cases[["tied times, stratified, rho 1"]] <-
    fit(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1, STRAT2), ties, 1)

  no_expected <- trial3
  high <- no_expected$TRT01P == "High dose"
  no_expected$AVAL[high] <- first_event / 2
  no_expected$EVENT[high] <- 0L
  cases[["group without expected events"]] <-
    fit(Surv(AVAL, EVENT) ~ TRT01P, no_expected)
  cases[["group without expected events, stratified"]] <-
    fit(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1), no_expected)

  one_stratum <- trial3
  high <- one_stratum$TRT01P == "High dose" & one_stratum$STRAT1 == "Asia"
  one_stratum$AVAL[high] <- first_event / 2
  one_stratum$EVENT[high] <- 0L
  cases[["group without expected events in one stratum"]] <-
    fit(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1), one_stratum)

  missing_arm <- trial3[
    !(trial3$TRT01P == "High dose" & trial3$STRAT1 == "Asia"),
  ]
  cases[["group missing from a stratum"]] <-
    fit(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1), missing_arm)

  small <- ties[c(1:6, 151:156), ]
  cases[["small sample"]] <- fit(Surv(AVAL, EVENT) ~ TRT01P, small)

  for (rho in c(0, 1, 0.5)) {
    for (rate in c(0.01, 0.0005)) {
      one_sample <- trial
      one_sample$expected <- exp(-rate * one_sample$AVAL)
      cases[[paste("one sample, rate", rate, "rho", rho)]] <-
        fit(Surv(AVAL, EVENT) ~ offset(expected), one_sample, rho)
    }
  }
  ties$expected <- exp(-0.003 * ties$AVAL)
  cases[["one sample, tied times"]] <-
    fit(Surv(AVAL, EVENT) ~ offset(expected), ties)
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
