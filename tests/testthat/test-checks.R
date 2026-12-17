test_that("check_factor() validates factors", {
  expect_null(check_factor(factor(c("a", "b"))))
  expect_null(check_factor(factor("a"), mult_lvls = FALSE))

  expect_snapshot(error = TRUE, check_factor(letters))
  expect_snapshot(error = TRUE, check_factor(factor("a")))
  expect_snapshot(error = TRUE, check_factor(1:2, arg = "outcome"))
})

test_that("check_level() validates levels", {
  y <- factor(c("a", "b"), levels = c("b", "a"))

  expect_equal(check_level(NULL, y), "b")
  expect_equal(check_level("a", y), "a")

  expect_snapshot(error = TRUE, check_level(c("a", "b"), y))
  expect_snapshot(error = TRUE, check_level(NA_character_, y))
  expect_snapshot(error = TRUE, check_level("c", y))
})

test_that("select_columns() checks the number of columns", {
  df <- data.frame(a = 1, b = 2, c = 3)

  expect_equal(select_columns(rlang::quo(b), df, "x"), "b")
  expect_equal(
    select_columns(rlang::quo(c(a, c)), df, "x", max = 2),
    c("a", "c")
  )
  expect_equal(
    select_columns(rlang::quo(NULL), df, "x", min = 0, max = Inf),
    character(0)
  )

  expect_snapshot(error = TRUE, select_columns(rlang::quo(c(a, b)), df, "x"))
  expect_snapshot(
    error = TRUE,
    select_columns(rlang::quo(everything()), df, "x", max = 2)
  )
  expect_snapshot(
    error = TRUE,
    select_columns(rlang::quo(NULL), df, "x", max = Inf)
  )
  expect_snapshot(error = TRUE, select_columns(rlang::quo(z), df, "x"))
})

test_that("column type checks", {
  expect_null(check_numeric_column(1.5, "a", "x"))
  expect_null(check_whole_number_column(c(0, 1, NA), "a", "x"))
  expect_null(check_grouping_column(letters, "a", "x"))
  expect_null(check_grouping_column(factor("a"), "a", "x"))

  expect_snapshot(error = TRUE, check_numeric_column("a", "a", "x"))
  expect_snapshot(error = TRUE, check_whole_number_column(0.5, "a", "x"))
  expect_snapshot(error = TRUE, check_grouping_column(1, "a", "x"))
})

test_that("check_factor_column() requires a factor", {
  expect_null(check_factor_column(factor("a"), "a", "x"))

  expect_snapshot(error = TRUE, check_factor_column("a", "a", "x"))
  expect_snapshot(error = TRUE, check_factor_column(1, "a", "x"))
})

test_that("check_time_column() and check_event_column() validate survival columns", {
  expect_null(check_time_column(c(0, 1.5, NA), "a", "x"))
  expect_null(check_event_column(c(0L, 1L, NA), "a", "x"))

  expect_snapshot(error = TRUE, check_time_column(-1, "a", "x"))
  expect_snapshot(error = TRUE, check_time_column(Inf, "a", "x"))
  expect_snapshot(error = TRUE, check_event_column(c(1, 2, 3, 2), "a", "x"))
})
