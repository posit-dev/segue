# Update the censored-survival-table PR (#20) for main's new infrastructure

## Context

PR #20 (`censored_survival_table()`, Kaplan-Meier/Turnbull tables) branched before three PRs merged into `main`:

- #21 made segue objects hold several analyses: `code$r` is a list of calls, `code$sas` a list of `sas_proc()` arg lists, `results` a bare list with one element per call. `new_segue()` enforces it; `translate()` and `tidy.segue_object()` loop over the lists.
- #19 added `censored_logrank_test()` with the interface `(time, event, group, data, ..., strata, alternative, weights, na_rm = TRUE)`, new checks in `R/checks.R` (`check_factor_column()`, `check_time_column()`, `check_event_column()`, `check_no_missing()`), `Depends: R (>= 4.1.0)`, `survival (>= 3.8-0)`, and examples written as `if (rlang::is_installed(...)) {}` instead of `@examplesIf`.
- #22 bumped Suggests to `haven (>= 2.6.0)`.

The branch must be brought up to date with `main`, made to fit the new object structure, and given the same interface as the log-rank test. Decisions made with the user: full interface alignment; keep the KM table's SAS placeholders and change `censored_logrank_test()` to use the same style; fix the log-rank print method to follow the stdout rule in this PR.

When execution starts, copy this plan to `plans/2026-12-18-{hhmm}-update-km-table-for-main.md` in the repo (time at that point) and keep it current there.

## Checklist

### Phase 1: bring in main

- [x] Merge `main` into `censored-survival-table`. Git is blocked by auto mode and commits need the user's say-so, so the user runs `git merge main` (or explicitly allows it)
- [x] Resolve conflicts: `R/checks.R` (keep both sets of helpers), `tests/testthat/test-checks.R`, `tests/testthat/_snaps/checks.md`, `DESCRIPTION` (take main's Depends/Suggests versions, plus the branch's additions), `NAMESPACE` (regenerate), `inst/WORDLIST` (union)
- [x] Keep the branch's AGENTS.md print section and `format_missing_simple()` (main doesn't have them)

### Phase 2: segue object structure (#21)

- [x] `censored_survival_table()`: `code = list(r = list(cl), sas = list(sas_code))`, `results = list(res)`
- [x] `print.censored_survival_table()` and `tidy.censored_survival_table()` read `x$results[[1]]`
- [x] `@return` docs: `results` is "a list with one element, the [survival::survfit()] result"
- [x] Tests: `res$results` → `res$results[[1]]`, `res$code$r` → `res$code$r[[1]]`, `res$code$sas` → `res$code$sas[[1]]`
- [x] `test-helpers-printing.R`: the branch's new `new_segue(code = list(r = NULL, ...))` calls become `r = list()` (with `results = list()`)

### Phase 3: align the interface with `censored_logrank_test()`

- [x] Signature: `censored_survival_table(time, event, group = NULL, data, ..., type = NULL, method = c("survival", "survival_sas"), na_rm = TRUE)`; `...` still goes to `survfit()`
- [x] Rename `times` → `time` (still 1–2 columns), in code, docs, `options`, error messages, tests, `man/_rmd/censored_survival_table.Rmd`
- [x] `group` must be a factor: `check_factor_column()` replaces `check_grouping_column()`. Remove `check_grouping_column()` if nothing else uses it
- [x] `rlang::check_data_frame(data)` replaces the `is.data.frame()` check
- [x] `na_rm`: `rlang::check_bool()`. With `FALSE`, error through `check_no_missing()`, but keep the Surv-based rule that a missing upper time matters only for interval-censored rows (status 3). Pass only the columns that matter to `check_no_missing()`
- [x] Time columns: use `check_time_column()` (non-negative, finite) in place of `check_numeric_column()`. Keep `check_whole_number_column()` for `event`, because KM allows 1/2 and interval codes 0–3, which `check_event_column()` doesn't
- [x] `data_characteristics`: rename `samples` → `total` to match the log-rank test. Update the print method and tests
- [x] Examples (in `man/_rmd` or roxygen): `if (rlang::is_installed(...)) {}` style, with explicit `print()`
- [x] Add `@family Censored Survival Outcomes` to `censored_logrank_test()`

### Phase 4: `censored_logrank_test()` changes

- [x] SAS code uses the KM placeholder style: `time = "&time*&censor(0)"`, `strata` with `&strata` / `group=&group`, and no `data = "&dsn"` (the KM table has no `data=`). Update `@includeRmd man/_rmd/censored_logrank_test.Rmd` text if it shows SAS code
- [x] `print.censored_logrank_test()`: build the header with `cli::format_inline()` and write it, plus `format_missing_simple(x)`, with `cli::cat_line()`. No `cli_inform()`
- [x] Re-snapshot `_snaps/censored_logrank_test.md` and check the print snapshots have only `Output` sections
- [x] `report_missing_simple()` is still used by `print.bin_prop_test()`, so it stays

### Phase 5: finish

- [x] NEWS: no bullet. NEWS.md only has "Initial CRAN submission" and #19 added none either
- [x] `devtools::document()`, `air format .`
- [x] `devtools::test()`, `devtools::check()`, `pkgdown::check_pkgdown()` (if `_pkgdown.yml` exists after the merge)

## Details

- Merge resolution: `dplyr` stays in Imports (main had moved it to Suggests) because `strata_to_columns()` calls `dplyr::as_tibble()`. Its Suggests entry was removed.
- `check_grouping_column()` was removed, as nothing uses it now.
- `pkgdown::check_pkgdown()` skipped: there is no `_pkgdown.yml`.
- Left for follow-ups: `print.bin_prop_test()` still uses `report_missing_simple()` (messages), and `translate()` writes its section headers as messages (the `Message` sections in the translate snapshots).
- Result: all tests pass; `devtools::check()` 0 errors, 0 warnings, 0 notes.

- Reuse from main: `check_factor_column()`, `check_time_column()`, `check_no_missing()` (`R/checks.R`), `select_columns()` (already shared), `new_segue()` validation (`R/segue.R`).
- `translate()` already loops over `code$r`/`code$sas` on main, so it needs no change. `tidy.censored_survival_table()` keeps its own method (strata → columns).
- The KM fit stays evaluated on the subset `data`, with `data = quote(data)` in the call. That matches main's "readable call" approach.
- Main's merged code differs from #19's PR text (no pairwise/`reference_level` argument, `na_rm` in place of `na_action`), so follow the code, not the PR description.

## Verification

- `devtools::test(filter = "censored")`, then the full `devtools::test()`; review new snapshots with `testthat::snapshot_review()`
- Manual: `censored_survival_table(time, status, arm, data = surv_test_data())` with `print()`, `tidy()`, `translate()`; same for a 3-arm `censored_logrank_test()`. Check that `translate()` shows placeholders for both
- `devtools::check()` with 0 errors/warnings/notes
