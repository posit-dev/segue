# Creates sas-observed.csv, the PROC LIFETEST results for the cases in
# logrank.sas, once that program has been run in SAS. Run from the package
# root:
#
#   Rscript tests/testthat/fixtures/censored-logrank/make-sas-observed.R
#
# logrank.sas writes the ODS tables HomTests and HomStats as SAS data sets.
# The SAS version (&sysvlong) is stored in lifetest_session.sas7bdat and
# copied into sas-observed.csv. logrank.sas uses no system options that affect
# the results.
#
# Numbers are stored as the hex representation of the doubles, so that the
# tests use the exact bits that SAS computed.
#
# The column names of HomTests are not listed in the SAS documentation. The
# names below are checked, and the script stops if they differ. HomStats (the
# rank statistics) is kept as lifetest_stats.sas7bdat but not used yet: its
# layout needs to be checked against the SAS output first.

library(haven)

dir <- file.path("tests", "testthat", "fixtures", "censored-logrank")

read_results <- function(name) {
  dat <- read_sas(file.path(dir, paste0(name, ".sas7bdat")))
  zap_labels(zap_formats(dat))
}

session <- read_results("lifetest_session")
stopifnot(session$program_version == "2026-11-27.1")

tests <- read_results("lifetest_tests")
expected_cols <- c("case", "Test", "ChiSq", "DF", "ProbChiSq")
missing_cols <- setdiff(expected_cols, names(tests))
if (length(missing_cols) > 0) {
  stop(
    "HomTests doesn't have the columns ",
    paste(missing_cols, collapse = ", "),
    ". Its columns are: ",
    paste(names(tests), collapse = ", "),
    call. = FALSE
  )
}

dbl_to_hex <- function(x) {
  hex <- purrr::map_chr(x, function(val) {
    paste(as.character(writeBin(val, raw(), endian = "big")), collapse = "")
  })
  toupper(unname(hex))
}

observed <- data.frame(
  case = tests$case,
  test = trimws(tests$Test),
  df = tests$DF,
  chisq_hex = dbl_to_hex(tests$ChiSq),
  p_value_hex = dbl_to_hex(tests$ProbChiSq),
  sas_version = session$sysvlong
)

utils::write.csv(
  observed,
  file.path(dir, "sas-observed.csv"),
  row.names = FALSE
)
