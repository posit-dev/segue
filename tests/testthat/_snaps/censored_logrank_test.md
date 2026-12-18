# censored_logrank_test() warns about arms without complete rows

    Code
      res <- censored_logrank_test(time, event = status, group = rx, data = colon,
        strata = sex)
    Condition
      Warning:
      The arm "Lev+5FU" has no rows without missing values and is left out of the analysis.

# censored_logrank_test() uses the first arm with complete rows as the default reference

    Code
      res <- censored_logrank_test(time, event = status, group = rx, data = colon,
        strata = sex)
    Condition
      Warning:
      The arm "Obs" has no rows without missing values and is left out of the analysis.

# censored_logrank_test() errors if the reference arm has no complete rows

    Code
      censored_logrank_test(time, event = status, group = rx, data = colon, strata = sex,
        reference_level = "Obs")
    Condition
      Error in `censored_logrank_test()`:
      ! The reference arm "Obs" has no rows without missing values.

# censored_logrank_test() returns NA if a test can't be computed

    Code
      res <- censored_logrank_test(time, event = event, group = group, data = no_events)
    Condition
      Warning:
      The test of "RIT" vs. "Control" can't be computed: no events happened while both arms were at risk.

---

    Code
      res <- censored_logrank_test(time, event = status, group = rx, data = no_events3)
    Condition
      Warning:
      The test can't be computed: no events happened while at least two arms were at risk.

---

    Code
      res <- censored_logrank_test(time, event = event, group = group, data = no_overlap)
    Condition
      Warning:
      The test of "RIT" vs. "Control" can't be computed: no events happened while both arms were at risk.

# censored_logrank_test() errors on missing values with `na_rm = FALSE`

    Code
      censored_logrank_test(time, event = event, group = group, data = glioma, na_rm = FALSE)
    Condition
      Error in `censored_logrank_test()`:
      ! The analysis variables can't contain missing values with `na_rm = FALSE`.
      x `time` has 1 missing value.
      x `group` has 2 missing values.
      i Use `na_rm = TRUE` to remove the rows with missing values.

# censored_logrank_test() validates inputs

    Code
      censored_logrank_test(time, event = event, group = group, data = as.list(glioma))
    Condition
      Error in `censored_logrank_test()`:
      ! `data` must be a data frame, not a list.

---

    Code
      censored_logrank_test(c(time, time_neg), event = event, group = group, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! `time` must select exactly 1 column of `data`, not 2.

---

    Code
      censored_logrank_test(time, event = NOT_A_COLUMN, group = group, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! Can't select columns that don't exist.
      x Column `NOT_A_COLUMN` doesn't exist.

---

    Code
      censored_logrank_test(time_chr, event = event, group = group, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! The `time` column time_chr must be numeric, not a character vector.

---

    Code
      censored_logrank_test(time_neg, event = event, group = group, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! The `time` column time_neg can't contain negative values.

---

    Code
      censored_logrank_test(time_inf, event = event, group = group, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! The `time` column time_inf can't contain infinite values.

---

    Code
      censored_logrank_test(time, event = event_chr, group = group, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! The `event` column event_chr must be numeric, not a character vector.

---

    Code
      censored_logrank_test(time, event = event_lgl, group = group, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! The `event` column event_lgl must be numeric, not a logical vector.

---

    Code
      censored_logrank_test(time, event = event_half, group = group, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! The `event` column event_half must contain whole numbers.

---

    Code
      censored_logrank_test(time, event = event_12, group = group, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! The `event` column event_12 must contain only 0 (censored) and 1 (event).
      x It contains 2.

---

    Code
      censored_logrank_test(time, event = event, group = time, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! The `group` column time must be a factor, not an integer vector.

---

    Code
      censored_logrank_test(time, event = event, group = c(group, histology), data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! `group` must select exactly 1 column of `data`, not 2.

---

    Code
      censored_logrank_test(time, event = event, group = group_chr, data = glioma)
    Condition
      Error in `censored_logrank_test()`:
      ! The `group` column group_chr must be a factor, not a character vector.

---

    Code
      censored_logrank_test(time, event = event, group = group, data = glioma,
        strata = time)
    Condition
      Error in `censored_logrank_test()`:
      ! The `strata` column time must be a factor, not an integer vector.

---

    Code
      censored_logrank_test(time, event = event, group = group, data = glioma,
        strata = histology_chr)
    Condition
      Error in `censored_logrank_test()`:
      ! The `strata` column histology_chr must be a factor, not a character vector.

---

    Code
      censored_logrank_test(time, event = event, group = group, data = glioma[glioma$
        group == "Control", ])
    Condition
      Error in `censored_logrank_test()`:
      ! `group` must have at least two groups with complete data, not 1.

---

    Code
      censored_logrank_test(time, event = event, group = group, data = glioma,
        reference_level = "Placebo")
    Condition
      Error in `censored_logrank_test()`:
      ! Argument `reference_level` must be one of "Control" and "RIT".

---

    Code
      censored_logrank_test(time, event = event, group = group, data = glioma,
        alternative = "two.sided")
    Condition
      Error in `censored_logrank_test()`:
      ! `alternative` must be one of "two_sided", "lesser", or "greater", not "two.sided".
      i Did you mean "two_sided"?

---

    Code
      censored_logrank_test(time, event = event, group = group, data = glioma,
        weights = "gehan")
    Condition
      Error in `censored_logrank_test()`:
      ! `weights` must be one of "log_rank" or "peto_peto", not "gehan".

---

    Code
      censored_logrank_test(time, event = event, group = group, data = glioma, na_rm = "yes")
    Condition
      Error in `censored_logrank_test()`:
      ! `na_rm` must be `TRUE` or `FALSE`, not the string "yes".

# censored_logrank_test() allows one-sided tests and `reference_level` only with two arms

    Code
      censored_logrank_test(time, event = status, group = rx, data = colon,
        alternative = "lesser")
    Condition
      Error in `censored_logrank_test()`:
      ! With 3 arms, `alternative` must be "two_sided", not "lesser".

---

    Code
      censored_logrank_test(time, event = status, group = rx, data = colon,
        reference_level = "Obs")
    Condition
      Error in `censored_logrank_test()`:
      ! `reference_level` can only be used with two arms, not 3.

# censored_logrank_test() print method

    Code
      res <- print(censored_logrank_test(time, event = event, group = group, data = glioma))
    Message
      Log-rank test (two-sided), reference: Control
      No missing values

---

    Code
      print(censored_logrank_test(time, event = event, group = group, data = glioma,
        strata = histology, alternative = "lesser", weights = "peto_peto"))
    Message
      Peto-Peto test (stratified, one-sided, lesser), reference: Control
      i There were 2 missing cases that were removed prior to analysis.

# censored_logrank_test() print method for more than two arms

    Code
      print(censored_logrank_test(time, event = status, group = rx, data = colon,
        strata = sex))
    Message
      Log-rank test (stratified, two-sided)
      No missing values

# censored_logrank_test() shows R and SAS code

    Code
      translate(censored_logrank_test(time, event = event, group = group, data = glioma))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(time, event) ~ group, data = data, rho = 0)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time time*event(0);
        strata group / test=logrank;
      run;

---

    Code
      translate(censored_logrank_test(time, event = event, group = group, data = glioma,
        strata = c(histology, sex), weights = "peto_peto"))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(time, event) ~ group + strata(histology, 
          sex), data = data, rho = 1)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time time*event(0);
        strata histology sex / group=group test=fleming(1,0);
      run;

---

    Code
      translate(censored_logrank_test(time, event = status, group = rx, data = colon,
        strata = sex))
    Message
      -- R Code template -------------------------------------------------------------
    Output
      survival::survdiff(Surv(time, status) ~ rx + strata(sex), data = data, 
          rho = 0)
    Message
      
      -- SAS Code template -----------------------------------------------------------
    Output
      proc lifetest data=&dsn;
        time time*status(0);
        strata sex / group=rx test=logrank;
      run;

