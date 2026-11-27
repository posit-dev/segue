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
      ! `time` must be a numeric vector, not a character vector.

---

    Code
      censored_logrank_test(adtte, AVAL - 1000, CNSR == 0, TRT01P)
    Condition
      Error in `censored_logrank_test()`:
      ! `time` can't contain negative values.

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR, TRT01P)
    Condition
      Error in `censored_logrank_test()`:
      ! `event` must be a logical vector, not a double vector.
      i Use an expression that is `TRUE` for events, such as `event = CNSR == 0`.

---

    Code
      censored_logrank_test(adtte, AVAL, as.character(CNSR), TRT01P)
    Condition
      Error in `censored_logrank_test()`:
      ! `event` must be a logical vector, not a character vector.

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, AVAL)
    Condition
      Error in `censored_logrank_test()`:
      ! `group` must be a factor or a character vector, not a double vector.

---

    Code
      censored_logrank_test(adtte, AVAL, CNSR == 0, c(TRT01P, TRT01P))
    Condition
      Error in `censored_logrank_test()`:
      ! `group` must have one value per row of `data` (300), not 600.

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

