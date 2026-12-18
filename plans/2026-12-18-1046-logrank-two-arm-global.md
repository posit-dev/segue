# `censored_logrank_test()`: full support for two arms under `method = "global"`

## Context

With two arms, the global test and the single pairwise test are the same test: same `survdiff()` call, same chi-square, same R and SAS code. Yet `censored_logrank_test()` (`R/censored_logrank_test.R`) treats `method = "global"` with two arms as if there were more, which blocks or drops things that are well defined for two arms. The user's reprex (`coin::glioma`, two groups) fails with `alternative = "lesser"`.

Goal: with two arms, `method = "global"` supports everything that `method = "pairwise"` does today. If the user asks for `method = "pairwise"` with two arms, the method becomes `"global"`. With three or more arms nothing changes.

## What is blocked or lost today with two arms and `method = "global"`

Checked on `simulate_trial()` (two arms) with the current code:

1. **One-sided tests error.** `alternative = "lesser"` / `"greater"` aborts with "`method = "global"` needs `alternative = "two_sided"`".
2. **`reference_level` errors.** Any non-`NULL` value aborts with "`reference_level` can't be used with `method = "global"`".
3. **No reference arm is recorded.** `options$reference_level` is `NULL`, because `check_level()` only runs for pairwise.
4. **`tidy()` drops columns.** The global branch returns only `statistic`, `parameter`, `p.value`, `method`, `alternative`; pairwise also gives `group1`, `group2`, `o_minus_e`, `variance`. So the direction of the effect (the sign of O - E) is not reported.
5. **`print()` drops the reference.** Global prints `Log-rank test (global, two-sided)`; pairwise prints `..., reference: Control`.
6. **The reference arm isn't validated.** The checks that `reference_level` is a level of `group` and that it has complete rows run only for pairwise.
7. **Arms dropped by missing values count as arms.** The errors in items 1 and 2 run before the data are read, so 3 arms of which one has no complete rows still count as 3. The test that actually runs has 2 arms.

Not affected: the R and SAS code (identical for both methods with two arms), the "can't be computed" warning (already chosen by the number of arms tested), `data_characteristics`.

## Decisions (from the user)

- "Two arms" means two arms with complete rows, after missing values are removed. Unused factor levels don't count, as today.
- With two arms and no `reference_level`, the reference is the first remaining factor level (the first level with complete rows). An explicit `reference_level` with no complete rows still errors.
- `print()` keeps "global" in the label when `options$method` is `"global"`, two arms included, and adds the reference for two arms: `Log-rank test (global, two-sided), reference: Control`.
- `method = "pairwise"` with two arms becomes `"global"` (`options$method == "global"`). Checked for problems: the tests, code and results are identical, so the only visible changes are `options$method` and the print label. The switch can't happen at the very start of the function, because the number of arms is only known after the data are checked and missing values removed (item 7). It happens right after that step, which is before any test is computed, so it has no other effect.

## Checklist

- [x] Move the two `method = "global"` argument errors (one-sided `alternative`, non-`NULL` `reference_level`) after missing values are removed, and raise them only with more than two arms. Add the number of arms to the message, e.g. "`method = "global"` with 3 arms needs `alternative = "two_sided"`". Keep `rlang::arg_match()` for both arguments at the top
- [x] After missing values are removed, set `n_arms <- nlevels(group)`. If `n_arms == 2`, set `method <- "global"`
- [x] Reference arm: validate an explicit `reference_level` with `check_level()` against the arms in the data, as today, and keep the error when it has no complete rows. If `reference_level` is `NULL` and the arms are pairwise or two, use the first level of `group` after missing values are removed (`levels(group)[1]`). Record it in `options$reference_level` for two arms; keep `NULL` for global with three or more
- [x] `tidy()`: branch on the number of tested arms, not on `method`. One test of two arms goes through `logrank_pairwise_test()` (group columns, O - E, variance, one- or two-sided); global with three or more arms keeps `alt_tidy_survdiff()`. Done by branching on `options$reference_level`, which is `NULL` only for the global test of more than two arms
- [x] `print()`: add `, reference: <level>` whenever `options$reference_level` isn't `NULL`; keep "global" when `options$method == "global"`
- [x] Roxygen: the intro paragraph and `@param method` say that with two arms the method is always `"global"`, and that one-sided tests and `reference_level` work for two arms with either method. `@param alternative` and `@param reference_level`: "need `method = "pairwise"` with three or more arms". `@return`: `group1`, `group2`, `o_minus_e`, `variance` appear for pairwise tests and for two arms. Update `man/_rmd/censored_logrank_test.Rmd` ("More than two arms") to match
- [x] Tests (`tests/testthat/test-censored_logrank_test.R`):
  - two arms, default method: one-sided `lesser`/`greater` and `reference_level = "Experimental"` work and give the same `tidy()` as before with `method = "pairwise"`
  - two arms, `method = "pairwise"`: `options$method == "global"`, results identical to the default
  - `tidy()` of the two-arm global test has the group columns; the three-arm global test doesn't
  - three arms with one arm all missing: one-sided works (two arms remain); the default reference is the first remaining level
  - three arms, global: the two argument errors still happen (snapshots)
  - the existing "errors if the reference arm has no complete rows" test: with the default reference it now runs with the first remaining level (update the test and snapshot); the explicit `reference_level = "Control"` case still errors
  - print snapshots: two-arm global now shows the reference
- [x] Update tests that pass `method = "pairwise"` with two arms only to get the group columns; drop the argument where it is now redundant, keep it where the test is about the switch
- [x] Reprex check: the `coin::glioma` example from the request runs, with `alternative = "lesser"` and without
- [x] Also removed inline `if` from `print()` while changing it
- [x] `devtools::document()`, `air format .`, `devtools::test(filter = "censored_logrank|checks")` (review snapshot changes before accepting), `devtools::check()`

## Verification

- `censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = simulate_trial(), alternative = "lesser")` runs; its `tidy()` equals the current pairwise result.
- Two-arm results are identical whether `method` is `"global"` or `"pairwise"` (`expect_identical()` on the whole object).
- Three-arm behavior and snapshots are unchanged except for the error wording.
- `devtools::check()` is clean (apart from the known haven failures in `test-exact_binom_test_sas.R`, if haven is still 2.5.5 locally).
