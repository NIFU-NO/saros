# Regression guard for #653. data_label = "proportion" with the default
# digits = 0 rounded every proportion to a whole number: a bar chart had the
# label 0 on every bar, and a table had empty cells. digits now defaults to
# NULL: 2 decimal places for a proportion, 0 for every other data label.

first_row <- function(...) {
  tbl <- makeme(data = saros::ex_survey, dep = b_1, type = "cat_table_html", ...)
  unname(unlist(tbl[1, 1:3]))
}

testthat::test_that("a proportion gets two decimal places by default", {
  # b_1: 129, 143 and 28 of 300
  testthat::expect_identical(
    first_row(data_label = "proportion"),
    c("0.43", "0.48", "0.09")
  )
  plot <- makeme(data = saros::ex_survey, dep = b_1, data_label = "proportion")
  testthat::expect_setequal(unique(plot$data$.data_label), c("0.43", "0.48", "0.09"))
})

testthat::test_that("every other data label keeps 0 decimal places", {
  testthat::expect_identical(first_row(), c("43", "48", "9"))
  testthat::expect_identical(first_row(data_label = "percentage"), c("43%", "48%", "9%"))
  testthat::expect_identical(first_row(data_label = "count"), c("129", "143", "28"))
  # The same as with digits = 0 written out
  testthat::expect_identical(
    makeme(data = saros::ex_survey, dep = b_1, type = "cat_table_html"),
    makeme(data = saros::ex_survey, dep = b_1, type = "cat_table_html", digits = 0)
  )
  testthat::expect_identical(
    makeme(data = saros::ex_survey, dep = c_1, type = "int_table_html"),
    makeme(data = saros::ex_survey, dep = c_1, type = "int_table_html", digits = 0)
  )
})

testthat::test_that("a number of decimal places is used as given", {
  testthat::expect_no_warning(
    out <- first_row(data_label = "proportion", digits = 3)
  )
  testthat::expect_identical(out, c("0.430", "0.477", "0.093"))
  testthat::expect_identical(first_row(digits = 1), c("43.0", "47.7", "9.3"))
})

testthat::test_that("fewer than two for a proportion gives a warning", {
  testthat::expect_warning(
    out <- first_row(data_label = "proportion", digits = 0),
    "rounds every proportion to a whole number"
  )
  testthat::expect_identical(out, c("", "", ""))
  testthat::expect_warning(
    first_row(data_label = "proportion", digits = 1),
    "rounds every proportion to one decimal place"
  )
  # Not for the other data labels
  testthat::expect_no_warning(first_row(digits = 0))

  # Also when the number comes from global settings
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(new = list(digits = 0), fn_name = "makeme", quiet = TRUE)
  testthat::expect_warning(first_row(data_label = "proportion"), "whole number")
})

testthat::test_that("digits is still validated", {
  testthat::expect_identical(formals(makeme)$digits, NULL)
  testthat::expect_error(first_row(digits = "two"), "digits")
  testthat::expect_error(first_row(digits = -1), "digits")
})
