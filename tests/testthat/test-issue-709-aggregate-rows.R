# crosstable() groups its rows with aggregate_rows() instead of
# stats::aggregate(), which pasted a string for each row to group them and
# took most of the time of crosstable() on large data (#709). The results
# must be those of stats::aggregate(), row for row.

by_709 <- local({
  set.seed(709)
  n <- 200
  data.frame(
    f = factor(sample(c("a", "b", NA), n, TRUE), levels = c("b", "a", "unused")),
    o = factor(sample(c("lo", "hi"), n, TRUE), levels = c("lo", "hi"), ordered = TRUE),
    s = sample(c("y", "x", "z", NA), n, TRUE),
    stringsAsFactors = FALSE
  )
})

test_that("aggregate_rows() gives what stats::aggregate() gives (#709)", {
  n <- nrow(by_709)
  x <- data.frame(v = c(NA, seq_len(n - 1) / 7))
  for (cols in list("f", "s", c("f", "o"), c("s", "f", "o"), character())) {
    by <- by_709[, cols, drop = FALSE]
    for (fun in list(mean, stats::median)) {
      expect_identical(
        saros:::aggregate_rows(x, by, fun, na.rm = TRUE),
        stats::aggregate(x, by, fun, na.rm = TRUE),
        info = paste(cols, collapse = ", ")
      )
    }
    expect_identical(
      saros:::aggregate_rows(data.frame(x = rep(1L, n)), by, length),
      stats::aggregate(x = rep(1L, n), by = by, FUN = length),
      info = paste(cols, collapse = ", ")
    )
  }
})

test_that("aggregate_rows() keeps the first row of each group, as aggregate() does (#709)", {
  # 0.1 + 0.2 and 0.3 are one group, "0.3", for both
  by <- data.frame(g = c(0.1 + 0.2, 0.3, 1, 0.3))
  x <- data.frame(v = 1:4)
  expect_identical(
    saros:::aggregate_rows(x, by, sum),
    stats::aggregate(x, by, sum)
  )
})

test_that("aggregate_rows() leaves a call without complete groups to aggregate() (#709)", {
  by <- data.frame(g = factor(c(NA, NA), levels = "a"))
  x <- data.frame(v = 1:2)
  expect_identical(
    saros:::aggregate_rows(x, by, sum),
    stats::aggregate(x, by, sum)
  )
  expect_error(saros:::aggregate_rows(x[0, , drop = FALSE], by[0, , drop = FALSE], sum))
})

test_that("aggregate_complete() gives what the formula of aggregate() gives (#709)", {
  data <- data.frame(
    g = factor(c("a", "b", "a", NA, "b", "a")),
    h = c("x", "x", "y", "y", NA, "x"),
    .mean = c(1, NA, 3, 4, 5, 2.5),
    stringsAsFactors = FALSE
  )
  for (cols in list(c("g", "h", ".mean"), c("h", ".mean"), ".mean")) {
    expect_identical(
      saros:::aggregate_complete(data[cols], ".mean", mean, na.rm = TRUE),
      stats::aggregate(.mean ~ ., data = data[cols], FUN = mean, na.rm = TRUE),
      info = paste(cols, collapse = ", ")
    )
  }
  # No complete rows: both stop, and crosstable() gives NA
  no_rows <- data.frame(g = factor(c("a", "b")), .mean = c(NA_real_, NA))
  expect_error(saros:::aggregate_complete(no_rows, ".mean", mean, na.rm = TRUE))
  expect_error(stats::aggregate(.mean ~ ., data = no_rows, FUN = mean, na.rm = TRUE))
})
