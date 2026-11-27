# Simulated two-arm trial, as in .claude/log-rank.qmd. CNSR is 0 for events.
simulate_adtte <- function() {
  set.seed(14)
  n <- 300
  adtte <- data.frame(
    USUBJID = sprintf("SIM-%04d", seq_len(n)),
    TRT01P = factor(
      rep(c("Control", "Experimental"), length.out = n),
      levels = c("Control", "Experimental")
    ),
    STRAT1 = sample(c("Asia", "Europe", "North America"), n, replace = TRUE),
    STRAT2 = sample(c("ECOG 0", "ECOG 1"), n, replace = TRUE)
  )

  hazard <- 1 /
    300 *
    ifelse(adtte$TRT01P == "Experimental", 0.75, 1) *
    ifelse(adtte$STRAT2 == "ECOG 1", 1.5, 1)
  event_day <- ceiling(rexp(n, hazard))
  cutoff_day <- ceiling(runif(n, 90, 540))
  dropout_day <- ceiling(rexp(n, 1 / 1500))

  adtte$AVAL <- pmin(event_day, cutoff_day, dropout_day)
  adtte$CNSR <- ifelse(
    adtte$AVAL == event_day,
    0,
    ifelse(adtte$AVAL == cutoff_day, 1, 2)
  )
  adtte
}
