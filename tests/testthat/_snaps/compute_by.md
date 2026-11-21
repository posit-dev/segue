# compute_by() gives missing results for failed subgroups

    Code
      res <- compute_by(numeric_rank_test(y, g, data = df), s)
    Message
      1 of the 3 subgroups failed and has missing results.
      
      -- s = s3 ----------------------------------------------------------------------
      x `method = 'wilcoxon'` requires exactly two levels in the `group` column g after removing missing values, not 1.
      --------------------------------------------------------------------------------
      
      i Use `simplify = FALSE` to see all errors, warnings, messages, and printed output.

# compute_by() returns all results when all subgroups fail

    Code
      res <- compute_by(always_fail(data = df), c(s, k))
    Message
      All 9 subgroups failed, so the results are not simplified.
      
      -- s = s1, k = x ---------------------------------------------------------------
      x no {braces} for 2 rows
      -- s = s1, k = y ---------------------------------------------------------------
      x no {braces} for 1 rows
      -- s = s1, k = z ---------------------------------------------------------------
      x no {braces} for 1 rows
      -- s = s2, k = x ---------------------------------------------------------------
      x no {braces} for 1 rows
      -- s = s2, k = y ---------------------------------------------------------------
      x no {braces} for 2 rows
      --------------------------------------------------------------------------------
      
      i Only the first 5 errors are shown.

# compute_by() shows the captured text with verbose = TRUE

    Code
      res <- compute_by(noisy_rank_test(data = df), s, verbose = TRUE)
    Message
      
      -- s = s1 ----------------------------------------------------------------------
      rows: 2 
      i a message
      ! Warning: a warning
      -- s = s2 ----------------------------------------------------------------------
      rows: 4 
      i a message
      ! Warning: a warning
      -- s = s3 ----------------------------------------------------------------------
      rows: 4 
      i a message
      ! Warning: a warning
      --------------------------------------------------------------------------------
      
      1 of the 3 subgroups failed and has missing results.
      
      -- s = s1 ----------------------------------------------------------------------
      x too few rows
      --------------------------------------------------------------------------------
      
      i Use `simplify = FALSE` to see all errors, warnings, messages, and printed output.

---

    Code
      res <- compute_by(noisy_rank_test(data = df), s, simplify = FALSE, verbose = TRUE)
    Message
      
      -- s = s1 ----------------------------------------------------------------------
      rows: 2 
      i a message
      ! Warning: a warning
      x Error: too few rows
      -- s = s2 ----------------------------------------------------------------------
      rows: 4 
      i a message
      ! Warning: a warning
      -- s = s3 ----------------------------------------------------------------------
      rows: 4 
      i a message
      ! Warning: a warning
      --------------------------------------------------------------------------------
      

# compute_by() validates its arguments

    Code
      compute_by(fit, s)
    Condition
      Error in `compute_by()`:
      ! `expr` must be a function call, not a symbol.

---

    Code
      compute_by(numeric_rank_test(y, g), s)
    Condition
      Error in `compute_by()`:
      ! `expr` must have a `data` argument.

---

    Code
      compute_by(numeric_rank_test(y, g, data = df), c())
    Condition
      Error in `compute_by()`:
      ! `groups` must select at least one column of `data`.

---

    Code
      compute_by(numeric_rank_test(y, g, data = df), s, simplify = "yes")
    Condition
      Error in `compute_by()`:
      ! `simplify` must be `TRUE` or `FALSE`, not the string "yes".

---

    Code
      compute_by(numeric_rank_test(y, g, data = df), s, data = 1:3)
    Condition
      Error in `compute_by()`:
      ! `data` must be a data frame, not an integer vector.

