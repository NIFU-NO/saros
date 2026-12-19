# Regression guard for #647: n_range2() returned "0" for an int_plot_html of
# one variable without a variable label and without an independent variable.
# It counted the complete rows of `.value` and of every other column it did
# not know, and so took `.variable_label_original`, which is NA in every row
# when the variable has no label, for an independent variable. Every caption
# built from it read "N = 0".

unlabel <- function(data, variables) {
  for (variable in variables) {
    attr(data[[variable]], "label") <- NULL
  }
  data
}

testthat::test_that("n_range2 counts a numeric variable without a label", {
  unlabelled <- unlabel(saros::ex_survey, "c_1")
  plot <- makeme(data = unlabelled, dep = c_1, type = "int_plot_html")

  # Positive control: this is the data that tripped it
  testthat::expect_true(".variable_label_original" %in% colnames(plot$data))
  testthat::expect_true(all(is.na(plot$data$.variable_label_original)))

  testthat::expect_equal(n_range2(plot), "300")
  testthat::expect_equal(n_range2(plot), n_range(unlabelled, dep = c_1))
  testthat::expect_equal(
    as.character(get_fig_title_suffix_from_ggplot(plot, save = FALSE)),
    "N = 300"
  )
})

testthat::test_that("n_range2 counts a data frame without any labels", {
  plot <- makeme(data = mtcars, dep = mpg, type = "int_plot_html")
  testthat::expect_equal(n_range2(plot), "32")
  testthat::expect_equal(n_range2(plot), n_range(mtcars, dep = mpg))
})

testthat::test_that("n_range2 gives the same N with and without a label", {
  data <- saros::ex_survey
  data$c_1[1:7] <- NA
  labelled <- makeme(data = data, dep = c_1, type = "int_plot_html")
  unlabelled <- makeme(
    data = unlabel(data, "c_1"),
    dep = c_1,
    type = "int_plot_html"
  )
  testthat::expect_equal(n_range2(labelled), "293")
  testthat::expect_equal(n_range2(unlabelled), "293")
})

testthat::test_that("n_range2 still leaves out rows without the independent variable", {
  # The independent variable is still found and counted: its missing rows
  # are left out, with and without a label on the dependent variable.
  data <- saros::ex_survey
  data$x1_sex[1:10] <- NA
  for (d in list(data, unlabel(data, "c_1"))) {
    plot <- makeme(
      data = d,
      dep = c_1,
      indep = x1_sex,
      type = "int_plot_html",
      showNA = "never"
    )
    testthat::expect_equal(n_range2(plot), "290")
    testthat::expect_equal(
      n_range2(plot),
      n_range(d, dep = c_1, indep = x1_sex)
    )
  }
})
