# Writes the simulated trials from simulate-trials.R to CSV, so that
# logrank.sas analyzes them. Run from the package root:
#
#   Rscript inst/validation/censored-logrank/make-data.R
#
# All times are whole days, CNSR is 0 (event), 1, or 2 (censored), and EVENT
# is 0 or 1, so the CSV files hold the data exactly.

out_dir <- file.path("inst", "validation", "censored-logrank")
source(file.path(out_dir, "simulate-trials.R"))

adtte <- simulate_trial()
adtte3 <- simulate_trial3()
stopifnot(
  all(adtte$AVAL == round(adtte$AVAL)),
  all(adtte3$AVAL == round(adtte3$AVAL))
)

utils::write.csv(adtte, file.path(out_dir, "adtte.csv"), row.names = FALSE)
utils::write.csv(adtte3, file.path(out_dir, "adtte3.csv"), row.names = FALSE)
