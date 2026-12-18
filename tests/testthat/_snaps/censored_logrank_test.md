# censored_logrank_test() warns about arms without complete rows

    Code
      res <- censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial3,
        strata = STRAT1, method = "pairwise")
    Condition
      Warning:
      The arm "High dose" has no rows without missing values and is left out of the analysis.

# censored_logrank_test() uses the first arm with complete rows as the default reference

    Code
      res <- censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial3,
        strata = STRAT1, method = "pairwise")
    Condition
      Warning:
      The arm "Control" has no rows without missing values and is left out of the analysis.

# censored_logrank_test() errors if the reference arm has no complete rows

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial3,
        strata = STRAT1, method = "pairwise", reference_level = "Control")
    Condition
      Error in `censored_logrank_test()`:
      ! The reference arm "Control" has no rows without missing values.

# censored_logrank_test() returns NA if a test can't be computed

    Code
      res <- censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = no_events)
    Condition
      Warning:
      The test of "Experimental" vs. "Control" can't be computed: no events happened while both arms were at risk.

---

    Code
      res <- censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = no_events3)
    Condition
      Warning:
      The global test can't be computed: no events happened while at least two arms were at risk.

---

    Code
      res <- censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = no_overlap)
    Condition
      Warning:
      The test of "Experimental" vs. "Control" can't be computed: no events happened while both arms were at risk.

# censored_logrank_test() errors on missing values with `na_rm = FALSE`

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial, na_rm = FALSE)
    Condition
      Error in `censored_logrank_test()`:
      ! The analysis variables can't contain missing values with `na_rm = FALSE`.
      x `AVAL` has 1 missing value.
      x `TRT01P` has 2 missing values.
      i Use `na_rm = TRUE` to remove the rows with missing values.

# censored_logrank_test() validates inputs

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = as.list(trial))
    Condition
      Error in `censored_logrank_test()`:
      ! `data` must be a data frame, not a list.

---

    Code
      censored_logrank_test(c(AVAL, AVAL_NEG), event = EVENT, group = TRT01P, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! `time` must select exactly 1 column of `data`, not 2.

---

    Code
      censored_logrank_test(AVAL, event = NOT_A_COLUMN, group = TRT01P, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! Can't select columns that don't exist.
      x Column `NOT_A_COLUMN` doesn't exist.

---

    Code
      censored_logrank_test(AVAL_CHR, event = EVENT, group = TRT01P, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! The `time` column AVAL_CHR must be numeric, not a character vector.

---

    Code
      censored_logrank_test(AVAL_NEG, event = EVENT, group = TRT01P, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! The `time` column AVAL_NEG can't contain negative values.

---

    Code
      censored_logrank_test(AVAL_INF, event = EVENT, group = TRT01P, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! The `time` column AVAL_INF can't contain infinite values.

---

    Code
      censored_logrank_test(AVAL, event = EVENT_CHR, group = TRT01P, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! The `event` column EVENT_CHR must be numeric, not a character vector.

---

    Code
      censored_logrank_test(AVAL, event = EVENT_LGL, group = TRT01P, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! The `event` column EVENT_LGL must be numeric, not a logical vector.

---

    Code
      censored_logrank_test(AVAL, event = EVENT_HALF, group = TRT01P, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! The `event` column EVENT_HALF must contain whole numbers.

---

    Code
      censored_logrank_test(AVAL, event = EVENT_12, group = TRT01P, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! The `event` column EVENT_12 must contain only 0 (censored) and 1 (event).
      x It contains 2.

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = AVAL, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! The `group` column AVAL must be a factor, not a double vector.

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = c(TRT01P, STRAT1), data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! `group` must select exactly 1 column of `data`, not 2.

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P_CHR, data = trial)
    Condition
      Error in `censored_logrank_test()`:
      ! The `group` column TRT01P_CHR must be a factor, not a character vector.

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial,
        strata = AVAL)
    Condition
      Error in `censored_logrank_test()`:
      ! The `strata` column AVAL must be a factor, not a double vector.

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial,
        strata = STRAT1_CHR)
    Condition
      Error in `censored_logrank_test()`:
      ! The `strata` column STRAT1_CHR must be a factor, not a character vector.

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial[trial$
        TRT01P == "Control", ])
    Condition
      Error in `censored_logrank_test()`:
      ! `group` must have at least two groups with complete data, not 1.

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial,
        reference_level = "Placebo")
    Condition
      Error in `censored_logrank_test()`:
      ! Argument `reference_level` must be one of "Control" and "Experimental".

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial,
        alternative = "two.sided")
    Condition
      Error in `censored_logrank_test()`:
      ! `alternative` must be one of "two_sided", "lesser", or "greater", not "two.sided".
      i Did you mean "two_sided"?

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial,
        weights = "gehan")
    Condition
      Error in `censored_logrank_test()`:
      ! `weights` must be one of "log_rank" or "peto_peto", not "gehan".

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial,
        method = "all")
    Condition
      Error in `censored_logrank_test()`:
      ! `method` must be one of "global" or "pairwise", not "all".

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial, na_rm = "yes")
    Condition
      Error in `censored_logrank_test()`:
      ! `na_rm` must be `TRUE` or `FALSE`, not the string "yes".

# censored_logrank_test() needs `method = "pairwise"` for one-sided tests and `reference_level` with more than two arms

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial3,
        alternative = "lesser")
    Condition
      Error in `censored_logrank_test()`:
      ! `method = "global"` with 3 arms needs `alternative = "two_sided"`, not "lesser".
      i Use `method = "pairwise"` for one-sided tests.

---

    Code
      censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial3,
        reference_level = "Control")
    Condition
      Error in `censored_logrank_test()`:
      ! `reference_level` can't be used with `method = "global"` and 3 arms, which tests all arms at once.
      i Use `method = "pairwise"` to compare each arm with `reference_level`.

# censored_logrank_test() print method

    Code
      res <- print(censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial))
    Message
      Log-rank test (global, two-sided), reference: Control
      No missing values

---

    Code
      print(censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial,
        strata = STRAT1, alternative = "lesser", weights = "peto_peto"))
    Message
      Peto-Peto test (global, stratified, one-sided, lesser), reference: Control
      i There were 2 missing cases that were removed prior to analysis.

# censored_logrank_test() print method for the global test

    Code
      print(censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial3,
        strata = STRAT1))
    Message
      Log-rank test (global, stratified, two-sided)
      No missing values

# censored_logrank_test() shows R and SAS code

    Code
      translate(censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(AVAL, EVENT) ~ TRT01P, data = data, rho = 0)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time AVAL*EVENT(0);
        strata TRT01P / test=logrank;
      run;

---

    Code
      translate(censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial,
        strata = c(STRAT1, STRAT2), weights = "peto_peto"))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1, 
          STRAT2), data = data, rho = 1)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time AVAL*EVENT(0);
        strata STRAT1 STRAT2 / group=TRT01P test=fleming(1,0);
      run;

---

    Code
      translate(censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial3,
        strata = STRAT1, method = "pairwise"))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1), 
          data = data, subset = TRT01P %in% c("Control", "Low dose"), 
          rho = 0)
      
      survival::survdiff(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1), 
          data = data, subset = TRT01P %in% c("Control", "High dose"), 
          rho = 0)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time AVAL*EVENT(0);
        strata STRAT1 / group=TRT01P test=logrank;
        where TRT01P in ("Control", "Low dose");
      run;
      
      proc lifetest data=&dsn;
        time AVAL*EVENT(0);
        strata STRAT1 / group=TRT01P test=logrank;
        where TRT01P in ("Control", "High dose");
      run;

---

    Code
      translate(censored_logrank_test(AVAL, event = EVENT, group = TRT01P, data = trial3,
        strata = STRAT1))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(AVAL, EVENT) ~ TRT01P + strata(STRAT1), 
          data = data, rho = 0)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time AVAL*EVENT(0);
        strata STRAT1 / group=TRT01P test=logrank;
      run;

