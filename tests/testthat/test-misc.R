test_that("select_single_column() selects one column", {
  df <- data.frame(a = 1, b = 2, c = 3)

  expect_equal(select_single_column(rlang::quo(b), df, "x"), "b")
  expect_equal(select_single_column(rlang::quo("c"), df, "x"), "c")

  expect_snapshot(
    error = TRUE,
    select_single_column(rlang::quo(c(a, b)), df, "x")
  )
  expect_snapshot(
    error = TRUE,
    select_single_column(rlang::quo(starts_with("z")), df, "x")
  )
  expect_snapshot(error = TRUE, select_single_column(rlang::quo(z), df, "x"))
})

test_that("select_multi_column() selects one or more columns", {
  df <- data.frame(a = 1, b = 2, c = 3)

  expect_equal(select_multi_column(rlang::quo(b), df, "x"), "b")
  expect_equal(select_multi_column(rlang::quo(c(a, c)), df, "x"), c("a", "c"))

  expect_snapshot(
    error = TRUE,
    select_multi_column(rlang::quo(starts_with("z")), df, "x")
  )
  expect_snapshot(error = TRUE, select_multi_column(rlang::quo(z), df, "x"))
})
