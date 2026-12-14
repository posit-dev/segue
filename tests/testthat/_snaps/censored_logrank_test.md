# censored_logrank_test() warns about arms without complete rows

    Code
      res <- censored_logrank_test(adtte3, AVAL, CNSR == 0, TRT01P, strata = STRAT1)
    Condition
      Warning:
      The arm "High dose" has no rows without missing values and is left out of the analysis.

# censored_logrank_test() errors if the reference arm has no complete rows

    Code
      censored_logrank_test(adtte3, AVAL, CNSR == 0, TRT01P, strata = STRAT1)
    Condition
      Error in `censored_logrank_test()`:
      ! The reference arm "Control" has no rows without missing values.

---

    Code
      censored_logrank_test(adtte3, AVAL, CNSR == 0, TRT01P, strata = STRAT1,
      reference_level = "Control")
    Condition
      Error in `censored_logrank_test()`:
      ! The reference arm "Control" has no rows without missing values.

# censored_logrank_test() returns NA if a test can't be computed

    Code
      res <- censored_logrank_test(no_events, AVAL, CNSR == 0, TRT01P)
    Condition
      Warning:
      The test of "Experimental" vs. "Control" can't be computed: no events happened while both arms were at risk.

---

    Code
      res <- censored_logrank_test(no_events3, AVAL, CNSR == 0, TRT01P, method = "global")
    Condition
      Warning:
      The global test can't be computed: no events happened while at least two arms were at risk.

---

    Code
      res <- censored_logrank_test(no_overlap, AVAL, CNSR == 0, TRT01P)
    Condition
      Warning:
      The test of "Experimental" vs. "Control" can't be computed: no events happened while both arms were at risk.

# censored_logrank_test() errors on missing values with `na_rm = FALSE`

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, na_rm = FALSE)
    Condition
      Error in `censored_logrank_test()`:
      ! The analysis variables can't contain missing values with `na_rm = FALSE`.
      x `AVAL` has 1 missing value.
      x `TRT01P` has 2 missing values.
      i Use `na_rm = TRUE` to remove the rows with missing values.

# censored_logrank_test() warns when `event` is `CNSR`

    Code
      res <- censored_logrank_test(adtte, AVAL, CNSR, TRT01P)
    Condition
      Warning in `censored_logrank_test()`:
      `event` is `CNSR`, which ADaM codes as 0 for events, the opposite of `event`.
      i Did you mean `event = CNSR == 0`?

# censored_logrank_test() validates inputs

    Code
      censored_logrank_test(as.list(adtte), AVAL, CNSR == 0, TRT01P)
    Condition
      Error in `censored_logrank_test()`:
      ! `data` must be a data frame, not a list.

---

    Code
      censored_logrank_test(adtte, as.character(AVAL), CNSR == 0, TRT01P)
    Condition
      Error in `censored_logrank_test()`:
      ! `time` (`as.character(AVAL)`) must be a numeric vector, not a character vector.

---

    Code
      censored_logrank_test(adtte, AVAL - 1000, CNSR == 0, TRT01P)
    Condition
      Error in `censored_logrank_test()`:
      ! `time` (`AVAL - 1000`) can't contain negative values.

---

    Code
      censored_logrank_test(adtte, AVAL / 0, CNSR == 0, TRT01P)
    Condition
      Error in `censored_logrank_test()`:
      ! `time` (`AVAL/0`) can't contain infinite values.

---

    Code
      censored_logrank_test(adtte, AVAL, as.character(CNSR), TRT01P)
    Condition
      Error in `censored_logrank_test()`:
      ! `event` (`as.character(CNSR)`) must be a logical or numeric vector, not a character vector.

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, AVAL)
    Condition
      Error in `censored_logrank_test()`:
      ! `group` (`AVAL`) must be a factor or character vector, not a double vector.

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, strata = AVAL)
    Condition
      Error in `censored_logrank_test()`:
      ! `strata` (`AVAL`) must be a factor or character vector, not a double vector.

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, c(TRT01P, TRT01P))
    Condition
      Error in `censored_logrank_test()`:
      ! `group` must have one value per row of `data`.
      x `c(TRT01P, TRT01P)` has 600 values, but `data` has 300 rows.

---

    Code
      censored_logrank_test(adtte[adtte$TRT01P == "Control", ], AVAL, CNSR == 0,
      TRT01P)
    Condition
      Error in `censored_logrank_test()`:
      ! `group` must have at least two groups with complete data, not 1.

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, reference_level = "Placebo")
    Condition
      Error in `censored_logrank_test()`:
      ! Argument `reference_level` must be one of "Control" and "Experimental".

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, alternative = "two.sided")
    Condition
      Error in `censored_logrank_test()`:
      ! `alternative` must be one of "two_sided", "lesser", or "greater", not "two.sided".
      i Did you mean "two_sided"?

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, weights = "gehan")
    Condition
      Error in `censored_logrank_test()`:
      ! `weights` must be one of "log_rank" or "peto_peto", not "gehan".

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, method = "all")
    Condition
      Error in `censored_logrank_test()`:
      ! `method` must be one of "pairwise" or "global", not "all".

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, method = "global",
      alternative = "lesser")
    Condition
      Error in `censored_logrank_test()`:
      ! `method = "global"` needs `alternative = "two_sided"`, not "lesser".

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, method = "global",
      reference_level = "Control")
    Condition
      Error in `censored_logrank_test()`:
      ! `reference_level` can't be used with `method = "global"`, which tests all arms at once.

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, na_rm = "yes")
    Condition
      Error in `censored_logrank_test()`:
      ! `na_rm` must be `TRUE` or `FALSE`, not the string "yes".

# censored_logrank_test() print method

    Code
      res <- print(censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P))
    Message
      Log-rank test (two-sided), reference: Control
      No missing values

---

    Code
      print(censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P, strata = STRAT1,
      alternative = "lesser", weights = "peto_peto"))
    Message
      Peto-Peto test (stratified, one-sided, lesser), reference: Control
      i There were 2 missing cases that were removed prior to analysis.

# censored_logrank_test() print method for the global test

    Code
      print(censored_logrank_test(adtte3, AVAL, CNSR == 0, TRT01P, strata = STRAT1,
      method = "global"))
    Message
      Log-rank test (global, stratified, two-sided)
      No missing values

# censored_logrank_test() shows R and SAS code

    Code
      translate(censored_logrank_test(adtte, AVAL, CNSR == 0, TRT01P))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(AVAL, CNSR == 0) ~ TRT01P, data = data, 
          rho = 0)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time AVAL*&censor(&censor_values);
        strata TRT01P / test=logrank;
      run;

---

    Code
      translate(censored_logrank_test(adtte, AVAL, EVENT, TRT01P))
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
      translate(censored_logrank_test(adtte, AVAL, STATUS, TRT01P))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(AVAL, STATUS) ~ TRT01P, data = data, 
          rho = 0)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time AVAL*STATUS(1);
        strata TRT01P / test=logrank;
      run;

---

    Code
      translate(censored_logrank_test(adtte, AVAL / 30, CNSR == 0, TRT01P, strata = c(
        STRAT1, STRAT2), weights = "peto_peto"))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(AVAL/30, CNSR == 0) ~ TRT01P + strata(STRAT1, 
          STRAT2), data = data, rho = 1)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time &time*&censor(&censor_values);
        strata STRAT1 STRAT2 / group=TRT01P test=fleming(1,0);
      run;

---

    Code
      translate(censored_logrank_test(adtte3, AVAL, CNSR == 0, TRT01P, strata = STRAT1))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1), 
          data = data, subset = TRT01P %in% c("Control", "Low dose"), 
          rho = 0)
      
      survival::survdiff(Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1), 
          data = data, subset = TRT01P %in% c("Control", "High dose"), 
          rho = 0)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time AVAL*&censor(&censor_values);
        strata STRAT1 / group=TRT01P test=logrank;
        where TRT01P in ("Control", "Low dose");
      run;
      
      proc lifetest data=&dsn;
        time AVAL*&censor(&censor_values);
        strata STRAT1 / group=TRT01P test=logrank;
        where TRT01P in ("Control", "High dose");
      run;

---

    Code
      translate(censored_logrank_test(adtte3, AVAL, CNSR == 0, TRT01P, strata = STRAT1,
      method = "global"))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(AVAL, CNSR == 0) ~ TRT01P + strata(STRAT1), 
          data = data, rho = 0)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time AVAL*&censor(&censor_values);
        strata STRAT1 / group=TRT01P test=logrank;
      run;

