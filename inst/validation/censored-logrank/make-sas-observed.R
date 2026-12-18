# Creates sas-observed-tests.csv, the Proc Lifetest results for the cases in
# logrank.sas, once that program has been run in SAS. Run from the package
# root:
#
#   Rscript inst/validation/censored-logrank/make-sas-observed.R
#
# logrank.sas writes its ODS tables as SAS data sets to sas-output/, one per
# table and case, e.g. sas-output/tests_unstrat.sas7bdat. The SAS version
# (&sysvlong) is stored in sas-output/session.sas7bdat and copied into the
# fixtures. logrank.sas uses no system options that affect the results.
#
# Numbers are stored as the hex representation of the doubles, so that the
# tests use the exact bits that SAS computed.
#
# The column names of HomTests are not listed in the SAS documentation. The
# names below are checked, and the script stops if they differ.
#
# HomStats (the rank statistics, i.e. O - E per group) and the covariance
# matrices (logrankcov_*, flemingcov_*, petocov_*, wilcoxoncov_*) are not
# reshaped yet: their layout isn't documented, so this part is written once the
# SAS output can be inspected.

library(haven)

dir <- file.path("inst", "validation", "censored-logrank")
# The tests read the results from the fixtures.
out_dir <- file.path("tests", "testthat", "fixtures", "censored-logrank")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
cases <- c("unstrat", "strat", "arm3_global")

read_results <- function(name) {
  dat <- read_sas(file.path(dir, "sas-output", paste0(name, ".sas7bdat")))
  zap_labels(zap_meta(dat))
}

session <- read_results("session")
stopifnot(session$program_version == "2026-12-18.1")

read_tests <- function(case) {
  tests <- read_results(paste0("tests_", case))
  expected_cols <- c("Test", "ChiSq", "DF", "ProbChiSq")
  missing_cols <- setdiff(expected_cols, names(tests))
  if (length(missing_cols) > 0) {
    stop(
      "HomTests of case ",
      case,
      " doesn't have the columns ",
      paste(missing_cols, collapse = ", "),
      ". Its columns are: ",
      paste(names(tests), collapse = ", "),
      call. = FALSE
    )
  }
  tests$case <- case
  tests
}
tests <- purrr::list_rbind(purrr::map(cases, read_tests))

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
  file.path(out_dir, "sas-observed-tests.csv"),
  row.names = FALSE
)
