# keep_cols(), simple_descriptives() and the totals of crosstable() copy
# only the columns they use (#709). Unused columns change nothing but the
# position of the variables.

with_unused_columns <- function(data, n = 5) {
  set.seed(709)
  unused <- tibble::as_tibble(as.data.frame(matrix(
    stats::runif(nrow(data) * n),
    ncol = n,
    dimnames = list(NULL, paste0("unused_", seq_len(n)))
  )))
  dplyr::bind_cols(unused, data)
}

test_that("keep_cols() gives the same with unused columns (#709)", {
  wide <- with_unused_columns(ex_survey)
  keep <- function(data) {
    saros:::keep_cols(
      data,
      dep = c("b_1", "b_2", "b_3"),
      indep = "x1_sex",
      crowd = "others",
      mesos_var = "f_uni",
      mesos_group = "Uni of A",
      hide_for_crowd_if_cell_n_below = 12
    )
  }
  expect_identical(keep(wide), keep(ex_survey))
  expect_gt(nrow(keep(wide)$hidden), 0)
})

test_that("simple_descriptives() gives the same with unused columns (#709)", {
  data <- ex_survey
  data$b_ord <- factor(data$b_1, ordered = TRUE)
  wide <- with_unused_columns(data)
  describe <- function(data) {
    saros:::simple_descriptives(
      data,
      y_var = c("c_1", "c_2", "b_ord"),
      x_var = "x1_sex",
      categories_treated_as_na = "A bit"
    )
  }
  out <- describe(wide)
  expect_true(any(startsWith(names(out), ".na_count_")))
  out$.variable_position <- out$.variable_position - 5L
  expect_identical(out, describe(data))
})

test_that("crosstable() with totals keeps the positions of the data it gets (#709)", {
  wide <- with_unused_columns(ex_survey)
  cross <- function(data) {
    saros:::crosstable(
      data,
      dep = c("b_1", "b_2"),
      indep = "x1_sex",
      totals = TRUE
    )
  }
  out <- cross(wide)
  expect_identical(
    sort(unique(out$.variable_position)),
    match(c("b_1", "b_2"), names(wide))
  )
  out$.variable_position <- out$.variable_position - 5L
  expect_identical(out, cross(ex_survey))
})

test_that("sigtest_table_html gives the same with unused columns (#709)", {
  wide <- with_unused_columns(ex_survey)
  sigtest <- function(data) {
    out <- makeme(
      data,
      dep = b_1:b_3,
      indep = x1_sex:x2_human,
      type = "sigtest_table_html"
    )
    # The positions of the variables shift with the unused columns
    out[!startsWith(names(out), ".variable_position")]
  }
  out <- sigtest(wide)
  expect_gt(nrow(out), 0)
  expect_identical(out, sigtest(ex_survey))
})
