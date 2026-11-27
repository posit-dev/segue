# Writes the simulated trials from tests/testthat/helper-censored-logrank.R to
# CSV, so that logrank.sas analyzes the same data as the tests. Run from the
# package root:
#
#   Rscript tests/testthat/fixtures/censored-logrank/make-data.R
#
# All times are whole days and CNSR is 0 (event), 1, or 2 (censored), so the
# CSV files hold the data exactly.

source(file.path("tests", "testthat", "helper-censored-logrank.R"))
out_dir <- file.path("tests", "testthat", "fixtures", "censored-logrank")

adtte <- simulate_adtte()
adtte3 <- simulate_adtte3()
stopifnot(
  all(adtte$AVAL == round(adtte$AVAL)),
  all(adtte3$AVAL == round(adtte3$AVAL))
)

utils::write.csv(adtte, file.path(out_dir, "adtte.csv"), row.names = FALSE)
utils::write.csv(adtte3, file.path(out_dir, "adtte3.csv"), row.names = FALSE)
