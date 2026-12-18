test_that("report_missing_simple() is silent without missing data counts", {
  res <- new_segue(code = list(r = list(), sas = list()))

  expect_silent(out <- report_missing_simple(res))
  expect_identical(out, res)
})

test_that("format_missing_simple() returns the missing data text", {
  no_counts <- new_segue(code = list(r = list(), sas = list()))
  expect_identical(format_missing_simple(no_counts), character(0))

  none <- new_segue(
    code = list(r = list(), sas = list()),
    data_characteristics = list(missing = 0L)
  )
  expect_identical(format_missing_simple(none), "No missing values")

  some <- new_segue(
    code = list(r = list(), sas = list()),
    data_characteristics = list(missing = 2L)
  )
  expect_snapshot(cat(format_missing_simple(some)))
})
