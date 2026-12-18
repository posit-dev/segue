# `censored_logrank_test()`: global default, tidy-select columns, right censoring only

## Context

`censored_logrank_test()` (`R/censored_logrank_test.R`) is new in the dev version (not on `main`), so these API changes need no deprecation and no `NEWS.md` bullet.

1. The global test of all arms is what `survival::survdiff()` and `Proc Lifetest` compute by default, so it becomes the default `method`.
2. The `time` and `event` columns should work like those in the upcoming `censored_survival_table()` (PR #20, local branch `censored-survival-table`): tidy-select columns, with the same documentation and checks.
3. The docs and code shouldn't refer to ADaM data or specifications.
4. The docs should say that only right-censored data are allowed.

Decisions from the user:

- Keep the existing errors. Under the new default, `alternative = "lesser"/"greater"` or a non-`NULL` `reference_level` errors unless `method = "pairwise"` is given explicitly.
- Switch `time`, `event` (and `group`) from data-masking to tidy-select, as in PR #20. Expressions such as `CNSR == 0` stop working.
- `event` accepts only 0 (censored) and 1 (event). The 1/2 coding is neither documented nor accepted.
- Change existing all-caps `PROC LIFETEST` in prose to `Proc Lifetest`.

## Checklist

### Phase 1: global default

- [x] Change the signature to `method = c("global", "pairwise")`
- [x] Roxygen: list `"global"` first in `@param method` and mark it as the default. In `@param reference_level` and `@param alternative`, say that they need `method = "pairwise"`
- [x] Rewrite the intro paragraph and the "More than two arms" section of `man/_rmd/censored_logrank_test.Rmd` so they present `"global"` as the default

### Phase 2: time and event columns (following PR #20)

- [x] Copy `select_columns()`, `check_numeric_column()`, `check_whole_number_column()` and `check_grouping_column()` from `R/checks.R` on `censored-survival-table` into `R/checks.R`, word for word so the later merge is clean, with their tests from `tests/testthat/test-checks.R` and the snapshots
- [x] In `censored_logrank_test()`, replace the `enquo()`/`eval_tidy()` plumbing for `time`, `event` and `group` with `select_columns()` (one column each), then run `check_numeric_column()` on `time`, `check_whole_number_column()` on `event` and `check_grouping_column()` on `group`. Keep the existing non-negative and finite checks on `time`, with error messages in the same style as the column checks (new `check_time_column()`, `check_event_column()` in `R/checks.R`)
- [x] Add an `event` check that errors unless every non-missing value is 0 or 1 (snapshot test)
- [x] Remove the code that becomes dead: `check_time()`, `check_event()` and its `CNSR` warning, `check_grouping()` and `check_one_per_row()` if nothing else uses them, the `labels` expressions, `sas_censor_value`, the `&censor`/`&time`/`&group` placeholders and `sas_column()`. SAS code becomes `time = "{time}*{event}(0)"`
- [x] Roxygen `@param time`/`@param event`/`@param group`: copy the wording of PR #20 (for example, "One column of `data` with whole numbers for the event status. Uses <tidy-select> to specify the value."), with event codes 0 = censored and 1 = event only. No 1/2 coding
- [x] Add a note in Details that only right-censored data are allowed (the test uses `Surv(time, event)` with `type = "right"`)
- [x] Update the `.time`/`.event`/`.group` analysis-data construction and the missing-value messages (`check_no_missing()`) to use column names instead of expression labels

### Phase 3: remove ADaM mentions

- [x] Delete the "ADaM data" section of `man/_rmd/censored_logrank_test.Rmd` and the reference to it in `@param event`
- [x] Remove ADaM wording from code comments (`R/checks.R`, `R/censored_logrank_test.R`) and test helper comments (`tests/testthat/helper-censored-logrank.R`)
- [x] Test helpers: renamed to `simulate_trial()`/`simulate_trial3()` and added a 0/1 `EVENT` column used by the tests. `CNSR` stays in the helper data because the SAS fixture program (`fixtures/censored-logrank/logrank.sas`, via `make-data.R`) reads it; dropping it would mean changing and rerunning the SAS program
- [x] Check `inst/WORDLIST` for ADaM entries that no longer appear anywhere else

### Phase 4: SAS proc case

- [x] Change `PROC LIFETEST` in prose to `Proc Lifetest`: roxygen (about line 56), the code comment (about line 246), and the six places in `man/_rmd/censored_logrank_test.Rmd`. Leave SAS code as it is. Before finishing, grep the touched files for `PROC [A-Z]`

### Phase 5: tests and checks

- [x] `tests/testthat/test-censored_logrank_test.R`: change calls to `censored_logrank_test(trial, AVAL, EVENT, TRT01P, ...)`. Add `method = "pairwise"` where a test checks output that only pairwise gives (`group1`, `group2`, `o_minus_e`, `variance`, `reference_level`, a one-sided `alternative`, `options$method`, the SAS `WHERE`)
- [x] Remove the tests that no longer apply: the `.data`/`.env` pronouns, the `CNSR` warning, the `EVENT01`/`EVENT12` event codes, and expression labels in errors. Replace them with tests that the selection takes exactly one column and that `event` must be 0/1 (snapshots)
- [x] Rewrite the "same p-value for both methods with two arms" test: pairwise explicit, global by default. Add a test that the default is global (`options$method`, `options$reference_level` is `NULL`)
- [x] Add snapshot tests that the default errors with `alternative = "lesser"` and with `reference_level`, unless tests for these already exist
- [x] Run `devtools::document()` and `air format .`
- [x] Run `devtools::test(filter = "censored_logrank|checks")`, and review the snapshot changes before accepting them
- [x] Run `devtools::check()`: only failures are the 5 in `test-exact_binom_test_sas.R`, which predate this change (installed haven 2.5.5 doesn't export `zap_meta()`)
- [x] Restore `tests/testthat/test-sas_round.R` after `air format .` broke the hex float literal `0x1.2492492492485p-3`

## Details

- `rlang::arg_match(method)` and the existing conflict checks (about lines 127 to 140) stay. Only the order of the choices changes.
- `strata` already uses tidy-select (`tidyselect::eval_select()`). It can switch to `select_columns(min = 0, max = Inf)` and `check_grouping_column()` for consistency.
- Copying the PR #20 helpers word for word keeps the eventual merge of the two branches to identical hunks in `R/checks.R`.
- The README "Future Plans" list still names `censored_logrank_test()`, which is outside this change.

## Verification

- `devtools::test(filter = "censored_logrank|checks")` passes, and the snapshot diffs reflect only the intended changes.
- `censored_logrank_test(trial, AVAL, EVENT, TRT01P)` gives a one-row global `tidy()`, and `translate()` shows `time AVAL*EVENT(0);`.
- `alternative = "lesser"` without `method = "pairwise"` errors with the existing message. `event` with a value of 2 errors.
- `grep -rn "ADaM\|CNSR\|PROC [A-Z]" R man/_rmd tests/testthat/*.R` finds nothing for this function.
- `devtools::check()` is clean.
