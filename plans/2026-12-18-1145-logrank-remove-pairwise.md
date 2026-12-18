# `censored_logrank_test()`: remove the pairwise strategy

## Context

The user is removing `method = "pairwise"` (one two-arm test per arm against the reference arm) from `censored_logrank_test()`. The pairwise version is preserved on the branch `legacy-pairwise-log-rank` (last commit `950b6a2`). With it gone, the function runs one log-rank test of all arms. With two arms that test is the comparison of one arm with the reference arm, and it keeps the features added in `plans/2026-12-18-1046-logrank-two-arm-global.md`: one-sided tests, `reference_level`, and the group, O - E and variance columns of `tidy()`. The function is new in the dev version, so no `NEWS.md` bullet.

## Checklist

- [x] `R/censored_logrank_test.R`: remove the `method` argument, its `arg_match()`, the two-arm switch to `"global"`, `options$method`, and the pairwise branch of the test loop (`tested_arms`, the `subset` / `subset_expr` arguments and the SAS `WHERE`). The function fits one `survdiff()` of all arms. Keep `results`, `code$r` and `code$sas` as lists of length 1, as the segue object structure expects
- [x] With more than two arms, keep the errors for a one-sided `alternative` and for `reference_level`, reworded without `method`: e.g. "With 3 arms, `alternative` must be "two_sided", not "lesser"." and "`reference_level` can only be used with two arms, not 3."
- [x] Keep the two "can't be computed" warnings (two arms; more than two arms)
- [x] Rename `logrank_pairwise_test()` to `logrank_two_arm_test()`, and update the comments that mention pairwise
- [x] `tidy()`: two arms use `logrank_two_arm_test()`, more arms use `alt_tidy_survdiff()`
- [x] `print()`: drop the "global" label, since there is only one kind of test; keep the reference for two arms
- [x] Roxygen: remove `@param method`; rewrite the intro paragraph (one test of all arms; with two arms, one-sided tests and `reference_level`); `@param reference_level` and `@param alternative` say "only with two arms"; `@return` column notes say "only with two arms"
- [x] `man/_rmd/censored_logrank_test.Rmd`: replace the "More than two arms: `"global"` and `"pairwise"`" section with a "More than two arms" section about the single test of all arms. Keep a short note that `DIFF=`/`ADJUST=` in `Proc Lifetest` give pairwise comparisons that this function doesn't
- [x] Tests (`tests/testthat/test-censored_logrank_test.R`): remove the tests that only exist for pairwise (each arm against the reference, reference arm that isn't first with three arms, both methods giving the same result, `method = "all"` error, pairwise `translate()` snapshot) and every `method =` argument; update the three-arm error snapshots, the dropped-arm tests and the print snapshots
- [x] SAS fixtures (`tests/testthat/fixtures/censored-logrank/`): remove the `arm3_low` and `arm3_high` cases and the macro's `where` parameter from `logrank.sas`, and the two cases from `cases` in `make-sas-observed.R`. Bumped `program_version` to 2026-12-18.1 in both files. No test reads these results yet; the SAS edit can't be run here
- [ ] `inst/WORDLIST`: drop words that no longer appear (skipped: the spelling check passes and stale entries are harmless)
- [x] `devtools::document()`, `air format .`, `devtools::test(filter = "censored_logrank|checks")` (review snapshot changes before accepting), `devtools::check()`, and `grep -rn pairwise R man tests` finds nothing about the log-rank test

## Verification

- `censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial, alternative = "lesser")` gives the same `tidy()` as before.
- Three arms give one global test; `alternative = "lesser"` and `reference_level` error.
- `devtools::check()` is clean.
