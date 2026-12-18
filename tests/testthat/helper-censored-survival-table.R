surv_test_data <- function() {
  data.frame(
    start = c(0, 0, 1, 2),
    time = c(5, 3, 8, 6),
    status = c(1L, 0L, 1L, 1L),
    arm = factor(c("a", "b", "a", "b")),
    site = factor(c("s1", "s1", "s2", "s2")),
    x = c(0.5, 1, 1.5, 2)
  )
}

# `status` codes for `type = "interval"`: 0 = right censored, 1 = event,
# 2 = left censored, 3 = interval censored (between `lower` and `upper`).
surv_interval_test_data <- function() {
  data.frame(
    lower = c(2, 4, 1, 3, 5, 2),
    upper = c(4, 4, 1, 6, 5, 7),
    status = c(3L, 1L, 2L, 3L, 0L, 3L),
    arm = factor(rep(c("a", "b"), each = 3)),
    # Each arm/site stratum has a row that is not right censored; a stratum
    # with only right-censored rows makes survfit() warn.
    site = factor(c("s1", "s2", "s1", "s1", "s1", "s2"))
  )
}

# Values that broom cannot parse from the strata labels ("=" and ", "), a
# factor with non-alphabetical levels, and values of different lengths so that
# survival::strata() pads the labels with trailing spaces.
surv_strata_test_data <- function() {
  data.frame(
    time = c(5, 3, 8, 6, 2, 9, 4, 7),
    status = c(1, 0, 1, 1, 1, 0, 1, 1),
    lbl = factor(rep(c("x=1, y", "z"), 4)),
    site = factor(
      rep(c("site one", "s2"), each = 4),
      levels = c("s2", "site one")
    ),
    arm = factor(rep(c("a", "a", "long arm", "long arm"), 2))
  )
}

# Left-censored data for `type = "left"`: `status` is 0 when the event happened
# before `time` and 1 for an event at `time`.
surv_left_test_data <- function() {
  data.frame(
    time = c(2, 3, 5, 6, 8, 4, 7, 1),
    status = c(1L, 0L, 1L, 0L, 1L, 1L, 0L, 1L),
    arm = factor(rep(c("a", "b"), 4))
  )
}
