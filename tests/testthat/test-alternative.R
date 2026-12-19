test_that("convert_alternative() converts values", {
  expect_equal(convert_alternative("two_sided"), "two.sided")
  expect_equal(convert_alternative("greater"), "greater")
  expect_equal(convert_alternative("lesser"), "less")
})

test_that("convert_alternative() validates inputs", {
  expect_snapshot(error = TRUE, convert_alternative("less"))
  expect_snapshot(error = TRUE, convert_alternative("two.sided"))
})

test_that("tidy_alternative() uses the segue values", {
  x <- data.frame(alternative = c("two.sided", "less", "greater", "other"))
  expect_equal(
    tidy_alternative(x)$alternative,
    c("two_sided", "lesser", "greater", "other")
  )
  expect_identical(tidy_alternative(data.frame(a = 1)), data.frame(a = 1))
})
