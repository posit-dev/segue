# `censored_logrank_test()`: require factors for `group` and `strata`

## Context

`censored_logrank_test()` (`R/censored_logrank_test.R`) currently accepts factor or character columns for `group` and `strata` (via `check_grouping_column()`). The user wants both to be factors. A factor makes the order of the arms explicit, so the default reference arm (the first level) for `method = "pairwise"` never depends on alphabetical order. This follows the work in `plans/2026-12-17-1612-logrank-global-default.md` and is still in the dev version, so no `NEWS.md` bullet is needed.

## Checklist

- [x] Add `check_factor_column(x, col, arg, call)` to `R/checks.R`, in the same style as the column checks: "The {.arg {arg}} column {.field {col}} must be a factor, not {.obj_type_friendly {x}}." Leave `check_grouping_column()` as it is, because it is a word-for-word copy from PR #20 (`censored_survival_table()` allows character groups)
- [x] In `censored_logrank_test()`, use `check_factor_column()` for `group` and for each `strata` column in place of `check_grouping_column()`
- [x] Roxygen: `@param group` becomes "One factor column of `data` for the treatment arms…"; `@param strata` becomes "Zero or more factor columns…". `@param reference_level`: "The default `NULL` uses the first level of `group` that has rows"
- [x] Keep the existing handling of unused levels: `levels(factor(...))` drops levels without rows, so the default reference arm is the first level that has rows
- [x] Test helpers (`tests/testthat/helper-censored-logrank.R`): wrap `STRAT1`/`STRAT2` in `factor()` in `simulate_trial()` and `simulate_trial3()`. `factor()` doesn't use the RNG, so the data and all numeric results stay the same
- [x] `tests/testthat/test-checks.R`: add `check_factor_column()` to the column type checks (passes for a factor, snapshot errors for character and numeric)
- [x] `tests/testthat/test-censored_logrank_test.R`: in "validates inputs", add snapshot errors for a character `group` and a character `strata` column. The existing numeric `group`/`strata` snapshots change wording ("must be a factor")
- [x] Add a test that the order of the factor levels, not the alphabet, sets the default reference arm (for example `TRT01P` with levels `c("Experimental", "Control")` gives `group2 == "Experimental"` with `method = "pairwise"`)
- [x] Run `devtools::document()` and `air format .` (air 0.13.0)
- [x] Run `devtools::test(filter = "censored_logrank|checks")`, and review the snapshot changes before accepting them
- [x] Run `devtools::check()`. The 5 known failures in `test-exact_binom_test_sas.R` (haven 2.5.5 has no `zap_meta()`) don't count

## Details

- `check_factor()` in `R/checks.R` (used by `bin_prop_test()`) checks a vector argument with `rlang::stop_input_type()` and also requires two or more levels. The column checks report the column name, so a new column-style helper fits better here than reusing `check_factor()`.
- `make-data.R` writes the helper data to CSV, and factors are written the same way as character columns, so the SAS fixtures don't change.

## Verification

- `censored_logrank_test(trial, AVAL, EVENT, TRT01P, strata = STRAT1)` works with factor columns. With `STRAT1` as character, it errors with "The `strata` column STRAT1 must be a factor, not a character vector."
- Every result in the existing tests is unchanged, and only the wording of error snapshots changes.
- `devtools::check()` shows only the known haven failures.
