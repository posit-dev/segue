test_that("compute_by() matches direct calls on each subgroup", {
  skip_if_not_installed("coin")
  df <- rank_test_data()
  res <- numeric_rank_test(y, g, data = df) |> compute_by(s)

  expect_equal(res, direct_rank_tests(df, "s"))
})

test_that("compute_by() returns all results with simplify = FALSE", {
  skip_if_not_installed("coin")
  df <- rank_test_data()
  res <- numeric_rank_test(y, g, data = df) |>
    compute_by(s, simplify = FALSE)

  expect_named(
    res,
    c(
      "s",
      ".subset",
      ".object",
      ".result",
      ".error",
      ".warnings",
      ".messages",
      ".output"
    )
  )
  expect_equal(res$s, c("s1", "s2", "s3"))
  purrr::walk(res$.object, \(x) expect_s3_class(x, "numeric_rank_test"))
  purrr::walk(res$.error, expect_null)
  expect_equal(
    dplyr::bind_rows(res$.result),
    direct_rank_tests(df, "s")[, -1]
  )
  expect_named(res$.subset[[1]], c("y", "g", "k"))
})

test_that("compute_by() finds `data` given by position", {
  skip_if_not_installed("coin")
  df <- rank_test_data()
  res <- numeric_rank_test(y, g, df) |> compute_by(s)

  expect_equal(res, direct_rank_tests(df, "s"))
})

test_that("compute_by() uses variables from the calling environment", {
  skip_if_not_installed("coin")
  df <- rank_test_data()
  alt <- "greater"
  res <- numeric_rank_test(y, g, data = df, alternative = alt) |>
    compute_by(s)

  expect_equal(res, direct_rank_tests(df, "s", alternative = "greater"))
})

test_that("compute_by() can replace the data of the call", {
  skip_if_not_installed("coin")
  df <- rank_test_data()
  other <- df
  other$y <- rev(other$y)
  res <- numeric_rank_test(y, g, data = df) |> compute_by(s, data = other)

  expect_equal(res, direct_rank_tests(other, "s"))
})

test_that("compute_by() is not affected by columns named `call` or `env`", {
  skip_if_not_installed("coin")
  df <- rank_test_data()
  df$call <- 1
  df$env <- 1
  res <- numeric_rank_test(y, g, data = df) |> compute_by(s)

  expect_equal(res, direct_rank_tests(df, "s"))
})

test_that("compute_by() gives missing results for failed subgroups", {
  skip_if_not_installed("coin")
  df <- rank_test_data()
  df$g[df$s == "s3"] <- "a"

  expect_snapshot(res <- numeric_rank_test(y, g, data = df) |> compute_by(s))
  expect_equal(res[1:2, ], direct_rank_tests(df[df$s != "s3", ], "s"))
  expect_equal(res$s[3], "s3")
  expect_all_true(is.na(unlist(res[3, -1])))
})

test_that("compute_by() returns all results when all subgroups fail", {
  df <- rank_test_data()

  expect_snapshot(res <- always_fail(data = df) |> compute_by(c(s, k)))
  expect_equal(nrow(res), 9)
  expect_named(
    res,
    c(
      "s",
      "k",
      ".subset",
      ".object",
      ".result",
      ".error",
      ".warnings",
      ".messages",
      ".output"
    )
  )
  purrr::walk(res$.error, \(x) expect_s3_class(x, "simpleError"))
})

test_that("compute_by() captures output, messages, and warnings", {
  skip_if_not_installed("coin")
  df <- rank_test_data()
  df_small <- df[-(1:2), ]

  expect_silent(
    res <- noisy_rank_test(data = df_small) |> compute_by(s, simplify = FALSE)
  )
  expect_equal(res$.output[[1]], "rows: 2 ")
  expect_equal(res$.messages[[1]], "a message")
  expect_equal(res$.warnings[[1]], "a warning")
  expect_equal(conditionMessage(res$.error[[1]]), "too few rows")
  expect_null(res$.object[[1]])
  expect_null(res$.error[[2]])
  expect_s3_class(res$.object[[2]], "numeric_rank_test")
})

test_that("compute_by() shows the captured text with verbose = TRUE", {
  skip_if_not_installed("coin")
  df <- rank_test_data()[-(1:2), ]

  expect_snapshot(
    res <- noisy_rank_test(data = df) |> compute_by(s, verbose = TRUE)
  )
  expect_snapshot(
    res <- noisy_rank_test(data = df) |>
      compute_by(s, simplify = FALSE, verbose = TRUE)
  )
})

test_that("compute_by() validates its arguments", {
  skip_if_not_installed("coin")
  df <- rank_test_data()
  fit <- numeric_rank_test(y, g, data = df)

  expect_snapshot(error = TRUE, fit |> compute_by(s))
  expect_snapshot(error = TRUE, numeric_rank_test(y, g) |> compute_by(s))
  expect_snapshot(
    error = TRUE,
    numeric_rank_test(y, g, data = df) |> compute_by(c())
  )
  expect_snapshot(
    error = TRUE,
    numeric_rank_test(y, g, data = df) |> compute_by(s, simplify = "yes")
  )
  expect_snapshot(
    error = TRUE,
    numeric_rank_test(y, g, data = df) |> compute_by(s, data = 1:3)
  )
})

test_that("capture_eval() collects the result and the conditions", {
  res <- capture_eval({
    print("hi")
    message("msg")
    warning("wrn")
    1
  })
  expect_equal(
    res,
    list(
      result = 1,
      error = NULL,
      warnings = "wrn",
      messages = "msg",
      output = "[1] \"hi\""
    )
  )

  res_error <- capture_eval(stop("oops"))
  expect_null(res_error$result)
  expect_equal(conditionMessage(res_error$error), "oops")
})
