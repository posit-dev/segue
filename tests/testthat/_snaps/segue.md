# new_segue() validates inputs

    Code
      new_segue(code = 1)
    Condition
      Error:
      ! The `code` argument should be a list.

---

    Code
      new_segue(code = list(r = list()))
    Condition
      Error:
      ! The `code` argument should be a list with elements named "r" and "sas".

---

    Code
      new_segue(code = list(r = NULL, sas = list()))
    Condition
      Error:
      ! The "r" element of `code` should be a list of calls, not NULL.

---

    Code
      new_segue(code = list(r = quote(f(x)), sas = list()))
    Condition
      Error:
      ! The "r" element of `code` should be a list of calls, not a call.

---

    Code
      new_segue(code = list(r = list(quote(f(x)), 1), sas = list()))
    Condition
      Error:
      ! Each element of `code$r` should be a call, not a number.

---

    Code
      new_segue(code = list(r = list(), sas = 1))
    Condition
      Error:
      ! The "sas" element of `code` should be a list, not a number.

---

    Code
      new_segue(code = list(r = list(), sas = list("freq")))
    Condition
      Error:
      ! Each element of `code$sas` should be a list of `sas_proc()` arguments, not a string.

---

    Code
      new_segue(code = cls, options = 1)
    Condition
      Error:
      ! The `options` argument should be a list, not a number.

---

    Code
      new_segue(code = cls, results = 1)
    Condition
      Error:
      ! The `results` argument should be a list, not a number.

---

    Code
      new_segue(code = cls, results = stats::binom.test(4, 6))
    Condition
      Error:
      ! The `results` argument should be a list, not a <htest> object.

---

    Code
      new_segue(code = cls, results = list(1, 2))
    Condition
      Error:
      ! The `results` argument should have one element per call in `code$r` (1), not 2.

---

    Code
      new_segue(code = cls, results = list(1), data_characteristics = 1)
    Condition
      Error:
      ! The `data_characteristics` argument should be a list, not a number.

---

    Code
      new_segue(code = cls, results = list(1), ptype = 1)
    Condition
      Error:
      ! The `ptype` argument should be a data frame or `NULL`, not a number.

