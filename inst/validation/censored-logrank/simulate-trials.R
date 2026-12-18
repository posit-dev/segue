# The simulated trials that make-data.R writes to CSV for logrank.sas.

# Simulated two-arm trial with 300 patients: Control and Experimental (true
# hazard ratio 0.75), two stratification factors (STRAT1 with three regions,
# STRAT2 with ECOG 0/1, where ECOG 1 has a 1.5 times higher hazard), and times
# in whole days. EVENT is 1 for events and 0 for censoring. CNSR gives the
# reason: 0 for events, 1 for censoring at the data cutoff, and 2 for dropout.
# logrank.sas reads CNSR.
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
