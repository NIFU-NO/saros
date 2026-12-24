# #656: int_table_html takes ordered factors, leaves the categories of
# categories_treated_as_na out of the statistics and counts them in a column
# each, and table_columns chooses the columns.

scale_data <- function() {
  lv <- c("Disagree", "Neutral", "Agree", "Don't know", "Not relevant")
  data <- data.frame(
    q1 = factor(
      c("Disagree", "Neutral", "Agree", "Agree", "Don't know", "Don't know", "Not relevant", NA),
      levels = lv,
      ordered = TRUE
    ),
    q2 = factor(
      c("Agree", "Agree", "Neutral", "Don't know", "Agree", "Neutral", "Agree", "Agree"),
      levels = lv[1:4],
      ordered = TRUE
    ),
    g = c("a", "a", "a", "a", "b", "b", "b", "b")
  )
  attr(data$q1, "label") <- "Scale - First"
  attr(data$q2, "label") <- "Scale - Second"
  data
}

na_cats <- c("Don't know", "Not relevant")

results_table <- function(...) {
  makeme(
    data = scale_data(),
    dep = c(q1, q2),
    type = "int_table_html",
    table_main_question_as_header = FALSE,
    categories_treated_as_na = na_cats,
    hide_for_crowd_if_category_k_below = 0,
    digits = 3,
    ...
  )
}

testthat::test_that("one call gives mean, SD, valid N and a count for each category treated as NA", {
  # Few answers, so `show_extremes` and `hide_median_if_n_below` are needed for
  # all the columns (#778)
  out <- results_table(show_extremes = TRUE, hide_median_if_n_below = 0)
  testthat::expect_equal(
    names(out),
    c(
      ".variable_label", "N", "N_valid", "N_missing", "Don't know",
      "Not relevant", "Mean", "SD", "Median", "MAD", "IQR", "Min", "Max"
    )
  )
  q1 <- out[out$.variable_label == "First", ]
  # Codes 1, 2, 3, 3; two "Don't know", one "Not relevant", one NA
  testthat::expect_equal(q1$N, 8)
  testthat::expect_equal(q1$N_valid, 4)
  testthat::expect_equal(q1$`Don't know`, 2)
  testthat::expect_equal(q1$`Not relevant`, 1)
  testthat::expect_equal(q1$N_missing, 1)
  testthat::expect_equal(q1$Mean, round(mean(c(1, 2, 3, 3)), 3))
  testthat::expect_equal(q1$SD, round(stats::sd(c(1, 2, 3, 3)), 3))
  testthat::expect_equal(c(q1$Min, q1$Max), c(1, 3))

  # q2 has no "Not relevant" level: its count is empty, not 0
  q2 <- out[out$.variable_label == "Second", ]
  testthat::expect_equal(q2$`Don't know`, 1)
  testthat::expect_true(is.na(q2$`Not relevant`))
  testthat::expect_equal(q2$N_valid, 7)
  testthat::expect_equal(q2$N_missing, 0)
})

testthat::test_that("table_columns chooses the columns and their order", {
  out <- results_table(
    table_columns = c("mean", "sd", "n_valid", "categories_treated_as_na")
  )
  testthat::expect_equal(
    names(out),
    c(".variable_label", "Mean", "SD", "N_valid", "Don't know", "Not relevant")
  )
  # Also for numeric variables, which have no counts
  out <- makeme(
    data = ex_survey,
    dep = c_1:c_2,
    type = "int_table_html",
    table_main_question_as_header = FALSE,
    table_columns = c("n_valid", "median", "categories_treated_as_na")
  )
  testthat::expect_equal(names(out), c(".variable_label", "N_valid", "Median"))
})

testthat::test_that("the counts are per group, and in the totals", {
  out <- results_table(
    indep = g,
    totals = TRUE,
    table_columns = c("n_valid", "categories_treated_as_na")
  )
  q1 <- out[out$.variable_label == "First", ]
  testthat::expect_equal(as.character(q1$g), c("a", "b", "Total"))
  testthat::expect_equal(q1$N_valid, c(4, 0, 4))
  testthat::expect_equal(q1$`Don't know`, c(0, 2, 2))
  testthat::expect_equal(q1$`Not relevant`, c(0, 1, 1))

  # A group without valid answers has no minimum or maximum
  out <- results_table(indep = g, table_columns = c("min", "max"))
  q1 <- out[out$.variable_label == "First", ]
  testthat::expect_equal(q1$Min, c(1, NA))
  testthat::expect_equal(q1$Max, c(3, NA))
})

testthat::test_that("without categories_treated_as_na, an ordered factor is summarised by all its levels", {
  out <- makeme(
    data = scale_data(),
    dep = c(q1, q2),
    type = "int_table_html",
    table_main_question_as_header = FALSE,
    digits = 3,
    show_extremes = TRUE
  )
  q1 <- out[out$.variable_label == "First", ]
  testthat::expect_equal(q1$N_valid, 7)
  testthat::expect_equal(q1$Max, 5)
  testthat::expect_false(any(na_cats %in% names(out)))
})

testthat::test_that("the questions are hidden one by one by the hide rules", {
  out <- results_table(hide_for_crowd_if_valid_n_below = 5)
  testthat::expect_equal(as.character(out$.variable_label), "Second")
})

testthat::test_that("numeric output is as before, with show_extremes = TRUE", {
  out <- makeme(
    data = ex_survey,
    dep = c_1:c_2,
    type = "int_table_html",
    table_main_question_as_header = FALSE,
    show_extremes = TRUE
  )
  testthat::expect_equal(
    names(out),
    c(".variable_label", "N", "N_valid", "N_missing", "Mean", "SD", "Median", "MAD", "IQR", "Min", "Max")
  )
})

testthat::test_that("a factor that is not ordered gives an error with a hint", {
  testthat::expect_error(
    makeme(data = ex_survey, dep = b_1:b_2, type = "int_table_html", table_main_question_as_header = FALSE),
    "ordered factor"
  )
  # int_plot_html still takes numbers only
  data <- scale_data()
  testthat::expect_error(
    makeme(data = data, dep = c(q1, q2), type = "int_plot_html"),
    "expects numeric variables"
  )
})

testthat::test_that("table_columns is validated", {
  testthat::expect_error(results_table(table_columns = "average"), "table_columns")
  testthat::expect_error(results_table(table_columns = c("mean", "mean")), "table_columns")
  testthat::expect_error(results_table(table_columns = character()), "table_columns")
})
