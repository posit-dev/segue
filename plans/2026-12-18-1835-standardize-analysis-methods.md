# Standardize the four analysis functions

## Overview

A review of `bin_prop_test()`, `censored_logrank_test()`, `censored_survival_table()`, and `numeric_rank_test()` found inconsistencies in their output, arguments, and internal helpers. The user decided which ones to fix in this PR (#15). Points 2 (default reference group) and 3 (`bin_prop_test()` print method) are left as they are. Point 8 (one way to evaluate engine calls and report their errors) becomes a GitHub issue.

## Checklist

- [x] 1. `tidy()` output: `alternative` uses the segue spelling (`"two_sided"`, `"lesser"`, `"greater"`) in all methods, including `tidy.segue_object()` (used by `bin_prop_test()`) and `tidy.censored_logrank_test()`. Columns follow broom's `htest` order (`statistic`, `p.value`, `parameter`, `method`, `alternative`); fix the Kruskal-Wallis order in `tidy.numeric_rank_test()`
- [x] 4. `bin_prop_test()` SAS code: use the `&var` placeholder and the default `data=&dsn`, like the other functions (no `"{data set}"`, `"{analysis column}"`, or `resp`)
- [x] 5 + 9. Shared helper in `R/checks.R` that warns about groups left with no complete rows and checks the number of remaining groups; use it in `censored_logrank_test()` and `numeric_rank_test()` (replaces `check_group_levels()`)
- [x] 6. `censored_logrank_test()`: `alternative = "two_sided"`, validated with `convert_alternative()`, like `bin_prop_test()` and `numeric_rank_test()`
- [x] 7. Shared helper `complete_analysis_data()` (subset columns, `check_no_missing()` with `na_rm = FALSE`, complete cases, missing count) used by `censored_logrank_test()` and `numeric_rank_test()`. `censored_survival_table()` keeps its `Surv()`-based rule
- [ ] 8. Open a GitHub issue: one way to evaluate engine calls (the code `translate()` shows is the code that ran) and to report engine errors
- [x] 10. Keep `dplyr` in Imports (needed later)
- [x] 11. `censored_logrank_test()` `options` records the column names: `time`, `event`, `group`, and `strata`
- [x] 12. `censored_survival_table()`: `data_characteristics` stops copying `options`; the zero-row prototype of the data becomes its own element, `ptype`, supported by `new_segue()` and documented in `segue_object`
- [x] Skill: add the conventions to `.claude/skills/new-segue-method/` (SKILL.md and templates)
- [x] `devtools::document()`, `air format .`, `devtools::test()`, `devtools::check()`

## Details

- Point 11 says "add strata for log-rank". The log-rank test already recorded `strata`; what was missing were the other column names, so all of them are recorded, as in the other two data-frame functions.
- Snapshots that change: tidy output with `alternative`, error messages for the group checks, log-rank `options`, and `bin_prop_test()` SAS code.
- Point 8: `gh issue create` failed (organization SAML enforcement). The issue text is ready to post; the user opens it, or retries once `gh` is authorized.
- `check_analysis_groups()` takes an optional `info` hint; `numeric_rank_test()` uses it to say how many groups each `method` compares, which the old `check_group_levels()` message said.
- The group warning now says `Warning in censored_logrank_test()` because the shared helper passes `call`.
- Result: 1564 tests pass; `devtools::check()`: 0 errors, 0 warnings, 0 notes.
