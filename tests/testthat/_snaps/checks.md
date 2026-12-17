# check_factor() validates factors

    Code
      check_factor(letters)
    Condition
      Error:
      ! `letters` must be a factor, not a character vector.

---

    Code
      check_factor(factor("a"))
    Condition
      Error:
      ! Argument `factor("a")` should be a <factor> with at least two levels.

---

    Code
      check_factor(1:2, arg = "outcome")
    Condition
      Error:
      ! `outcome` must be a factor, not an integer vector.

# check_level() validates levels

    Code
      check_level(c("a", "b"), y)
    Condition
      Error:
      ! `c("a", "b")` must be a single character value, not a character vector.

---

    Code
      check_level(NA_character_, y)
    Condition
      Error:
      ! `NA_character_` must be a single character value, not a character `NA`.

---

    Code
      check_level("c", y)
    Condition
      Error:
      ! Argument `"c"` must be one of "b" and "a".

# select_columns() checks the number of columns

    Code
      select_columns(rlang::quo(c(a, b)), df, "x")
    Condition
      Error:
      ! `x` must select exactly 1 column of `data`, not 2.

---

    Code
      select_columns(rlang::quo(everything()), df, "x", max = 2)
    Condition
      Error:
      ! `x` must select between 1 and 2 columns of `data`, not 3.

---

    Code
      select_columns(rlang::quo(NULL), df, "x", max = Inf)
    Condition
      Error:
      ! `x` must select at least 1 column of `data`, not 0.

---

    Code
      select_columns(rlang::quo(z), df, "x")
    Condition
      Error:
      ! Can't select columns that don't exist.
      x Column `z` doesn't exist.

# column type checks

    Code
      check_numeric_column("a", "a", "x")
    Condition
      Error:
      ! The `x` column a must be numeric, not a string.

---

    Code
      check_whole_number_column(0.5, "a", "x")
    Condition
      Error:
      ! The `x` column a must contain whole numbers.

---

    Code
      check_grouping_column(1, "a", "x")
    Condition
      Error:
      ! The `x` column a must be a factor or character vector, not a number.

# check_factor_column() requires a factor

    Code
      check_factor_column("a", "a", "x")
    Condition
      Error:
      ! The `x` column a must be a factor, not a string.

---

    Code
      check_factor_column(1, "a", "x")
    Condition
      Error:
      ! The `x` column a must be a factor, not a number.

# check_time_column() and check_event_column() validate survival columns

    Code
      check_time_column(-1, "a", "x")
    Condition
      Error:
      ! The `x` column a can't contain negative values.

---

    Code
      check_time_column(Inf, "a", "x")
    Condition
      Error:
      ! The `x` column a can't contain infinite values.

---

    Code
      check_event_column(c(1, 2, 3, 2), "a", "x")
    Condition
      Error:
      ! The `x` column a must contain only 0 (censored) and 1 (event).
      x It contains 2 and 3.

