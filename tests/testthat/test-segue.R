test_that("new_segue() creates objects", {
  res <- new_segue(
    code = list(r = list(quote(f(x))), sas = list(list(proc = "freq"))),
    results = list("result of f(x)"),
    classes = "thing"
  )
  expect_s3_class(res, c("thing", "segue_object"))
  expect_named(res, c("code", "results", "options", "data_characteristics"))

  res_empty <- new_segue(code = list(r = list(), sas = list()))
  expect_s3_class(res_empty, "segue_object")
  expect_equal(res_empty$code$r, list())
  expect_equal(res_empty$code$sas, list())

  res_ptype <- new_segue(
    code = list(r = list(), sas = list()),
    ptype = data.frame(a = factor(c("x", "y")))
  )
  expect_named(
    res_ptype,
    c("code", "results", "options", "data_characteristics", "ptype")
  )
  expect_equal(
    res_ptype$ptype,
    data.frame(a = factor(character(0), c("x", "y")))
  )
})

test_that("new_segue() validates inputs", {
  cls <- list(r = list(quote(f(x))), sas = list())

  expect_snapshot(error = TRUE, new_segue(code = 1))
  expect_snapshot(error = TRUE, new_segue(code = list(r = list())))
  expect_snapshot(error = TRUE, new_segue(code = list(r = NULL, sas = list())))
  expect_snapshot(
    error = TRUE,
    new_segue(code = list(r = quote(f(x)), sas = list()))
  )
  expect_snapshot(
    error = TRUE,
    new_segue(code = list(r = list(quote(f(x)), 1), sas = list()))
  )
  expect_snapshot(error = TRUE, new_segue(code = list(r = list(), sas = 1)))
  expect_snapshot(
    error = TRUE,
    new_segue(code = list(r = list(), sas = list("freq")))
  )
  expect_snapshot(error = TRUE, new_segue(code = cls, options = 1))
  expect_snapshot(error = TRUE, new_segue(code = cls, results = 1))
  expect_snapshot(
    error = TRUE,
    new_segue(code = cls, results = stats::binom.test(4, 6))
  )
  expect_snapshot(error = TRUE, new_segue(code = cls, results = list(1, 2)))
  expect_snapshot(
    error = TRUE,
    new_segue(code = cls, results = list(1), data_characteristics = 1)
  )
  expect_snapshot(
    error = TRUE,
    new_segue(code = cls, results = list(1), ptype = 1)
  )
})

test_that("tidy() works on segue objects", {
  y <- factor(c("a", "b", "a", "a"))
  res <- bin_prop_test(y)
  tidy_res <- tidy(res)

  expect_s3_class(tidy_res, "tbl_df")
  expect_equal(tidy_res$estimate, 0.75, ignore_attr = TRUE)
  expect_equal(tidy_res$p.value, res$results[[1]]$p.value)
  expect_equal(tidy_res$alternative, "two_sided")
})

test_that("tidy() has one row per result", {
  res <- new_segue(
    code = list(r = list(quote(f(x)), quote(g(x))), sas = list()),
    results = list(stats::binom.test(4, 6), stats::binom.test(2, 6))
  )
  tidy_res <- tidy(res)

  expect_equal(tidy_res$estimate, c(4 / 6, 2 / 6), ignore_attr = TRUE)
})
