# Prints, sends a message and a warning, and fails when there are fewer than
# four rows. Otherwise returns a Wilcoxon test.
noisy_rank_test <- function(data) {
  cat("rows:", nrow(data), "\n")
  message("a message")
  warning("a warning")
  if (nrow(data) < 4) {
    stop("too few rows")
  }
  numeric_rank_test(y, g, data = data)
}

always_fail <- function(data) {
  stop("no {braces} for ", nrow(data), " rows")
}

# The tidy results of `numeric_rank_test(y, g, ...)` run directly on each
# level of `by`.
direct_rank_tests <- function(data, by, ...) {
  levels <- sort(unique(data[[by]]))
  res <- lapply(levels, function(lvl) {
    subset <- data[data[[by]] == lvl, ]
    tidy(numeric_rank_test(y, g, data = subset, ...))
  })
  dplyr::bind_cols(
    tibble::tibble(!!by := levels),
    dplyr::bind_rows(res)
  )
}
