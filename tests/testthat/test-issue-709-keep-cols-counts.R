# keep_cols() counts the answers without table(), and without writing each
# answer with as.character(), which took seconds for a numeric column of
# 500 000 rows (#709). The counts, and so the variables hidden, must stay
# those of table() and as.character().

vectors_709 <- list(
  factor = factor(c("a", "b", NA, "a", "b", "a"), levels = c("a", "b", "unused")),
  na_level = addNA(factor(c("a", NA, "b", "a", "b", NA))),
  character = c("x", "NaN", NA, "x", "y", "x"),
  double = c(1.5, NaN, NA, 1.5, 0.1 + 0.2, 0.3),
  integer = c(3L, NA, 3L, 1L, 1L, 3L),
  logical = c(TRUE, NA, FALSE, TRUE, TRUE, FALSE),
  date = as.Date("2020-01-01") + c(0, 1, NA, 0, 1, 1)
)

positive_counts <- function(n) sort(as.vector(n[n > 0]))

test_that("char_ids() gives the strings of as.character() (#709)", {
  for (nm in names(vectors_709)) {
    x <- vectors_709[[nm]]
    v <- saros:::char_ids(x)
    expect_identical(v$key[v$id], as.character(x), info = nm)
    expect_false(anyDuplicated(v$key[!is.na(v$key)]) > 0, info = nm)
  }
})

test_that("table_ids() counts each vector as table() does (#709)", {
  for (nm in names(vectors_709)) {
    x <- vectors_709[[nm]]
    expect_identical(
      positive_counts(tabulate(saros:::table_ids(x))),
      positive_counts(table(x, useNA = "no")),
      info = nm
    )
  }
})

test_that("cell_counts() counts the cells of two vectors as table() does (#709)", {
  for (nm_x in names(vectors_709)) {
    for (nm_y in names(vectors_709)) {
      x <- vectors_709[[nm_x]]
      y <- vectors_709[[nm_y]]
      cells <- saros:::cell_counts(
        saros:::table_ids(x),
        saros:::table_ids(y),
        length(saros:::char_ids(x)$key)
      )
      expect_identical(
        sort(cells),
        positive_counts(table(x, y, useNA = "no")),
        info = paste(nm_x, "by", nm_y)
      )
    }
  }
})

test_that("cell_counts() counts as table() does with over a million possible cells (#709)", {
  set.seed(709)
  x <- sample(2000, 3000, replace = TRUE) + 0.5
  y <- sample(1000, 3000, replace = TRUE)
  x[1:5] <- NA
  y[6:10] <- NA
  x_ids <- saros:::table_ids(x)
  y_ids <- saros:::table_ids(y)
  nx <- length(saros:::char_ids(x)$key)
  expect_gt(max(x_ids + (y_ids - 1) * nx, na.rm = TRUE), 1e6)
  expect_identical(
    sort(saros:::cell_counts(x_ids, y_ids, nx)),
    positive_counts(table(x, y, useNA = "no"))
  )
})

test_that("keep_cols() counts the categories of a numeric column as before (#709)", {
  # 0.1 + 0.2 and 0.3 are both "0.3", one category, as table() counts them.
  # NaN is an answer for the valid N and the number of categories, but not
  # a category that table() counts.
  data <- data.frame(
    d = c(0.1 + 0.2, 0.3, 1, 1, NaN, NA),
    g = factor(c("m", "m", "f", "f", "f", "m"))
  )
  # As for a type that lists the values of a numeric column; for the others,
  # the category and cell rules do not apply to it (#516)
  keep <- function(...) {
    saros:::keep_cols(
      data,
      dep = "d",
      indep = "g",
      numeric_as_categories = TRUE,
      ...
    )
  }

  expect_identical(keep()$kept_vars, "d")

  out <- keep(hide_for_crowd_if_valid_n_below = 6)
  expect_identical(out$hidden$rule, "hide_for_crowd_if_valid_n_below")
  expect_identical(out$hidden$value, 5)

  out <- keep(hide_for_crowd_if_category_k_below = 4)
  expect_identical(out$hidden$rule, "hide_for_crowd_if_category_k_below")
  expect_identical(out$hidden$value, 3)

  out <- keep(hide_for_crowd_if_category_n_below = 3)
  expect_identical(out$hidden$rule, "hide_for_crowd_if_category_n_below")
  expect_identical(out$hidden$value, 2)

  expect_identical(keep(hide_for_crowd_if_cell_n_below = 2)$kept_vars, "d")
  out <- keep(hide_for_crowd_if_cell_n_below = 3)
  expect_identical(out$hidden$rule, "hide_for_crowd_if_cell_n_below")
  expect_identical(out$hidden$value, 2)
})

test_that("keep_cols() leaves out the categories treated as NA of a numeric column (#709)", {
  data <- data.frame(d = c(1, 2, 2, 99, 99, 99))
  out <- saros:::keep_cols(
    data,
    dep = "d",
    categories_treated_as_na = "99",
    hide_for_crowd_if_valid_n_below = 4
  )
  expect_identical(out$hidden$rule, "hide_for_crowd_if_valid_n_below")
  expect_identical(out$hidden$value, 3)
})
