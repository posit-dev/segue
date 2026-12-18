# Use real datasets in the log-rank tests and add examples

## Overview

The tests of `censored_logrank_test()` use two simulated trials with ADaM-style column names (`AVAL`, `EVENT`, `TRT01P`, `STRAT1`, `STRAT2`). Replace them with existing datasets from \pkg{coin} and \pkg{survival}, and add roxygen examples with `coin::glioma`. The SAS validation files in `tests/testthat/fixtures/censored-logrank/` keep the simulated data (decided), but move to `inst/validation/censored-logrank/` (requested): they are a developer tool for checking results against `Proc Lifetest`, not test fixtures, and no test reads them yet.

Decisions from the user:

- "1 group" in the request means the data condition that leads to a z statistic. In `censored_logrank_test()` that is a two-arm test with a one-sided `alternative`, so that example uses `alternative = "lesser"`.
- glioma's logical `event` is converted with `dplyr::mutate()` in the examples. `event` still accepts only 0/1.
- Leave the data of the SAS files as they are, but move the files to `inst/`.

## Checklist

- [x] Move all of `tests/testthat/fixtures/censored-logrank/` (`logrank.sas`, `make-data.R`, `make-sas-observed.R`, `adtte.csv`, `adtte3.csv`) to `inst/validation/censored-logrank/`, and remove the empty fixtures directory.
- [x] Move `simulate_trial()` and `simulate_trial3()` out of `tests/testthat/helper-censored-logrank.R` into `inst/validation/censored-logrank/simulate-trials.R`, and source that file in `make-data.R`, so the CSV data don't change.
- [x] Update the paths in these files: `source()` and `out_dir` in `make-data.R`, `dir` in `make-sas-observed.R`, `%let dir` and the header comment in `logrank.sas`, and the run instructions in each header. `make-sas-observed.R` keeps reading `sas-output/` next to `logrank.sas`, and writes `sas-observed-tests.csv` to `tests/testthat/fixtures/censored-logrank/`, where tests will read it once SAS has been run.
- [x] In the comments of these files, write `Proc Lifetest` in title case (SAS code stays lowercase).
- [x] Add data helpers to `helper-censored-logrank.R`, each of which skips if its package isn't installed:
  - `glioma_data()`: `coin::glioma` with `event` as integer. Two arms (`group`: Control, RIT), strata `histology` and `sex`, 37 rows.
  - `colon_data()`: the death records of `survival::colon` (`etype == 2`, 929 rows). Three arms (`rx`: Obs, Lev, Lev+5FU), `status` 0/1, `sex` as a factor (Female/Male), `differ` as a factor with its 23 natural missing values.
  - `survival::aml` for tied times in a small sample (two arms, `x`).
- [x] Rewrite `tests/testthat/test-censored_logrank_test.R` to use these data: two-arm tests use glioma (strata `histology`, and `histology` + `sex`), three-arm tests use colon (strata `sex`), missing-value tests use colon's `differ`, and edge cases (no events, no overlap, an arm with no complete rows) are made by changing a copy of these data.
- [x] Rebuild `survdiff_cases()` from glioma, colon, and aml: two and three arms, strata, rho 0/1/0.5, six groups (`rx` by `sex`), ties, groups without expected events, a group missing from a stratum, and one-sample fits with fewer and more events than expected.
- [x] Review and accept the changed snapshots (arm names and calls change).
- [x] Found while switching data: with glioma, the no-overlap case gave `survdiff()` a variance of 2.2e-16 instead of 0, so the test was reported as chi-square 0, p = 1 without a warning. `can_compute_logrank()` and the one-sided z now treat variances up to `sqrt(.Machine$double.eps)` as 0 (`is_positive_variance()` in `R/censored_logrank_test.R`).
- [x] Added a test with colon's natural missing values in `differ` used as strata.
- [x] Add `coin` to Suggests in `DESCRIPTION` (`dplyr` and `survival` are already there).
- [x] Add roxygen examples, each showing `tidy()`. They run only when every package they use is installed, using `rlang::is_installed()` as the condition: `@examplesIf rlang::is_installed(c("coin", "dplyr", "survival"))` (\pkg{survival} because `censored_logrank_test()` calls `survival::survdiff()`, and it is in Suggests):
  - two arms;
  - two arms, stratified by `histology`;
  - two arms, one-sided (`alternative = "lesser"`), which uses the z statistic.
- [x] `air format .`, `devtools::document()`, `devtools::test()`, `devtools::check()`.

## Details

Examples sketch (named arguments except the first, base pipe), under the `@examplesIf` line above:

```r
#' @examplesIf rlang::is_installed(c("coin", "dplyr", "survival"))
```


```r
glioma <- coin::glioma |> dplyr::mutate(event = as.integer(event))

# Two arms: the chi-square statistic
res <- censored_logrank_test(time, event = event, group = group, data = glioma)
res
tidy(res)

# Two arms, stratified by histology
res_strat <- censored_logrank_test(
  time,
  event = event,
  group = group,
  data = glioma,
  strata = histology
)
tidy(res_strat)

# A one-sided test uses the z statistic: does RIT have a lower hazard than
# Control, the reference arm?
res_lesser <- censored_logrank_test(
  time,
  event = event,
  group = group,
  data = glioma,
  alternative = "lesser"
)
tidy(res_lesser)
```

Validation snapshots build bad columns on a copy of glioma (character time, negative time, logical event, event coded 1/2, character group, and so on), as they do now on the simulated trial.

Snapshot test names and messages that mention "Low dose", "High dose", or "Experimental" change to the arm names of colon and glioma.
