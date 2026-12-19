# Update the numeric-rank-tests PR (#15) for main

## Context

PR #15 (`numeric_rank_test()`: Wilcoxon, stratified van Elteren Wilcoxon, and Kruskal-Wallis via \pkg{coin}) branched from `d91fb14`, before four PRs merged into `main`:

- #21: segue objects hold several analyses. `code$r` is a list of calls, `code$sas` a list of `sas_proc()` argument lists, `results` a bare list with one element per call. `new_segue()` enforces this; `translate()` and `tidy.segue_object()` loop over the lists.
- #19: `censored_logrank_test()`, with `select_columns()`, `check_factor_column()`, `check_no_missing()` etc. in `R/checks.R`, `Depends: R (>= 4.1.0)`, `coin` in Suggests, examples as `if (rlang::is_installed(...)) {}`.
- #20: `censored_survival_table()`, `format_missing_simple()` (`R/helpers-printing.R`), and the AGENTS.md rule that print methods write only to stdout.
- #22: `haven (>= 2.6.0)`.

Same job as for #20 (see `plans/2026-12-18-1549-update-km-table-for-main.md`): merge `main`, adapt to the new object structure, and align the interface with `censored_logrank_test()`. Decisions from the user: full interface alignment (`na_rm`, factor-only `group`/`strata`, `check_data_frame()`); look into several strata columns (findings below).

This plan was copied from plan mode at 17:58 and is kept current here.

## Checklist

### Phase 1: bring in main

- [x] Check out `numeric-rank-tests` and merge `main`. Git is blocked in auto mode and commits need the user's say-so, so the user runs `git checkout numeric-rank-tests && git merge origin/main` (or explicitly allows it)
- [x] Resolve conflicts (a dry-run `git merge-tree` shows 11): 
  - `R/segue.R`: take main's `new_segue()` (bare-list `results`, list `code$r`/`code$sas`); drop the branch's S4 allowance, since S4 results now sit inside the list. Keep the branch's `segue_object` doc topic but rewrite its Elements section for the list structure (`code$r` list of calls, may be empty; `code$sas` list of `sas_proc()` arg lists; `results` a list with one element per call), and switch its example to the `if (rlang::is_installed())` style
  - `tests/testthat/test-segue.R`: drop the branch's S4 `new_segue()` test (and the `segue_test_s4` class in `helper-segue.R`), or rewrite it as `results = list(new("segue_test_s4", x = 1))`
  - `R/checks.R`, `tests/testthat/test-checks.R`, `_snaps/checks.md`: drop `select_single_column()` and its tests in favor of main's `select_columns()`
  - `R/bin_prop_test.R`, `man/bin_prop_test.Rd`: keep main's code and examples, plus the branch's `\pkg{SAS}`, `@return` (segue object link; say `results` is a list with one `htest` object), and Proc Freq reference
  - `DESCRIPTION`: main's Depends/Imports/Suggests plus the branch's `tibble` import and `0.0.1.9000` version; `coin` once
  - `.Rbuildignore`, `inst/WORDLIST`: union. `NAMESPACE`: regenerate

### Phase 2: segue object structure (#21)

- [x] The three `numeric_rank_test_*()` helpers return `code = list(r = list(cl), sas = list(sas_code))`; the stratified helper with a non-asymptotic distribution returns `sas = list()`
- [x] `numeric_rank_test()` passes `results = list(orig_res$results)`
- [x] `tidy.numeric_rank_test()` reads `x$results[[1]]`
- [x] `@return`: `results` is a list with one element, the \pkg{coin} object
- [x] Tests: `res$results` → `res$results[[1]]`, `res$code$r` → `res$code$r[[1]]`, `res$code$sas` → `res$code$sas[[1]]`, including the SAS snapshot tests (`rlang::exec("sas_proc", !!!res$code$sas[[1]])`)

### Phase 3: align the interface with `censored_logrank_test()`

- [x] Signature: `numeric_rank_test(outcome, group, data, ..., strata = NULL, method, alternative, distribution, reference_choice, na_rm = TRUE)`; `rlang::check_dots_empty()` and `rlang::check_data_frame(data)` first, `rlang::check_bool(na_rm)`
- [x] Columns via `select_columns()`; `strata` with `min = 0, max = Inf` (see Phase 4)
- [x] `group` and `strata` must be factors: `check_factor_column()`; delete `check_grouping_column()`. Outcome check via `check_numeric_column()`
- [x] `na_rm = FALSE`: `check_no_missing()` over the analysis columns before the complete-case filter
- [x] Keep the existing post-filter checks (`check_group_levels()`, `droplevels()`), `options` (outcome/group/strata names), and `data_characteristics` (`missing`, `total`, already aligned) plus `groups`, `strata`, `reference`
- [x] `print.numeric_rank_test()`: header via `cli::format_inline()` and `format_missing_simple(x)`, both written with `cli::cat_line()`; no `cli_inform()`/`report_missing_simple()`. Print snapshots must have only `Output` sections
- [x] Examples: `if (rlang::is_installed(c("coin", "modeldata"))) {}` with explicit `print()`; same for `van_elteren_trafo()`. Check that `modeldata::ad_data$Class`/`Genotype` are factors (they are used as `group`/`strata`)
- [x] Update tests and snapshots for character `group`/`strata` (now errors), `na_rm`, and new error text from `select_columns()`

### Phase 4: several strata columns

- [x] `strata` may select several factor columns. The block is their cross-classification: R code `outcome ~ group | interaction(s1, s2, drop = TRUE)` (one column stays `| s1`), and `van_elteren_trafo(interaction(data$s1, data$s2, drop = TRUE))` (or `data[["s1"]]` for one)
- [x] Decision (user): use `interaction()` directly in both the formula and the `van_elteren_trafo()` argument, so `translate()` shows it in both places; no precomputed column and no change to `van_elteren_trafo()`'s interface
- [x] `data_characteristics$strata` is the number of non-empty combinations; `options$strata` is the character vector of column names
- [x] SAS: `tables &strata*&group*&var / cmh2 scores=modridit noprint` already covers several strata (Proc Freq treats every variable before the last two as strata). Document that `&strata` stands for the strata variables joined with `*`
- [x] Tests: two strata columns give the same result as one pre-computed `interaction()` column; check `code$r`
- [x] Docs for `strata`: one or more factor columns, crossed into strata

### Phase 5: other files on the branch

- [x] `.claude/skills/new-segue-method/SKILL.md` and `templates/function.R.tmpl`, `templates/test.R.tmpl`: list-based `code`/`results`, `select_columns()`, `check_factor_column()`, `na_rm`, `format_missing_simple()` + `cli::cat_line()` print methods, `if (rlang::is_installed())` examples, `[[1]]` in tests

### Phase 6: finish

- [x] NEWS: no bullet (NEWS.md only has "Initial CRAN submission", as for #19/#20)
- [x] `devtools::document()`, `air format .`
- [x] `devtools::test()`, `devtools::check()`, `pkgdown::check_pkgdown()` if `_pkgdown.yml` exists
- [x] Leave the work in the working tree; no commit or push without the user's request

## Details

- Multiple strata, findings (coin 1.4.6): `y ~ x | s1 * s2`, `| s1 + s2`, and `| s1:s2` all run without error but silently use only the first block variable (statistic equal to `| s1` alone; `| s2 * s1` equals `| s2`). `| interaction(s1, s2)` gives the true cross-classified strata. So the formula must use `interaction()`, never `*`. `coin::wilcoxsign_test()` is the paired signed-rank test (it needs an unreplicated complete block design), so it doesn't apply here.
- `van_elteren_trafo()` calls `check_factor(strata, mult_lvls = FALSE)`; `interaction(..., drop = TRUE)` returns a factor without empty levels, so it passes.
- `eval_rank_call()` evaluates in an env whose parent is the global env, so `interaction()` resolves from base.
- Results: the user ran the checkout and merge; conflicts were resolved by hand. The branch's `helper-segue.R` (only the S4 test class) was deleted. The multi-strata test uses a second strata column with 4 of 6 combinations present, because one combination with a single row makes coin fail ("block contains levels with less than two observations"). `NPAR` added to `inst/WORDLIST`. `pkgdown::check_pkgdown()` skipped: no `_pkgdown.yml`. All tests pass (1541); `devtools::check()`: 0 errors, 0 warnings, 0 notes.
- Reuse from main: `select_columns()`, `check_numeric_column()`, `check_factor_column()`, `check_no_missing()` (`R/checks.R`), `format_missing_simple()` (`R/helpers-printing.R`), `new_segue()` (`R/segue.R`). `translate()` and `tidy.segue_object()` already loop.

## Verification

- `devtools::test(filter = "numeric_rank")`, `devtools::test(filter = "segue|checks")`, then `devtools::test()`; review new snapshots with `testthat::snapshot_review()`
- Manual: each method on `modeldata::ad_data` with `print()`, `tidy()`, `translate()`; a two-strata stratified Wilcoxon; `na_rm = FALSE` with missing data
- `devtools::check()`: 0 errors, warnings, notes
