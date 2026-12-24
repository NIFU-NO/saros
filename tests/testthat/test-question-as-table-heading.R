# NIFU-NO/saros.base#209. The column of the questions had the heading
# `.variable_label` in every drafted report that did not set
# `table_main_question_as_header`. The question is now its heading by default.

living <- "How much do you like living in"
experience <- "How many years of experience do you have in"

with_labels <- function(...) {
  data <- ex_survey
  labels <- c(...)
  for (variable in names(labels)) {
    attr(data[[variable]], "label") <- labels[[variable]]
  }
  data
}

testthat::test_that("the question is the heading of its column by default (saros.base#209)", {
  heading <- function(...) names(makeme(data = ex_survey, ...))[1]
  testthat::expect_identical(heading(dep = b_1:b_3, type = "cat_table_html"), living)
  testthat::expect_identical(heading(dep = b_1:b_3, indep = x1_sex, type = "cat_table_html"), living)
  testthat::expect_identical(heading(dep = b_1:b_3, type = "cat_table_html", table_wide = FALSE), living)
  testthat::expect_identical(heading(dep = b_1:b_3, type = "cat_table_docx"), living)
  testthat::expect_identical(heading(dep = c_1:c_2, type = "int_table_html"), experience)
  testthat::expect_identical(
    heading(dep = c_1:c_2, indep = x1_sex, type = "int_table_html", totals = TRUE),
    experience
  )
  testthat::expect_identical(
    names(makeme(ex_survey, dep = open_comments, indep = x1_sex, type = "chr_table_html")),
    c("Do you have any comments to the survey?", "Gender")
  )
  # Only the heading differs
  with <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html")
  without <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html", table_main_question_as_header = FALSE)
  testthat::expect_identical(names(without)[1], ".variable_label")
  testthat::expect_identical(names(with)[-1], names(without)[-1])
  testthat::expect_equal(unname(as.list(with)), unname(as.list(without)))
})

testthat::test_that("a project can turn the question off as heading (saros.base#209)", {
  withr::defer(suppressMessages(global_settings_reset(fn_name = "makeme")))
  global_settings_set(list(table_main_question_as_header = FALSE), fn_name = "makeme", quiet = TRUE)
  testthat::expect_identical(
    names(makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html"))[1],
    ".variable_label"
  )
})

testthat::test_that("several questions are not joined into one heading (saros.base#209)", {
  data <- with_labels(b_1 = "First - A", b_2 = "Second - B", c_1 = "Third - C", c_2 = "Fourth - D")
  heading <- function(...) {
    names(suppressWarnings(makeme(data = data, ...)))[1]
  }
  testthat::expect_identical(heading(dep = b_1:b_2, type = "cat_table_html"), ".variable_label")
  testthat::expect_identical(heading(dep = c_1:c_2, type = "int_table_html"), ".variable_label")
  own <- list(table_heading_variable = "Question")
  testthat::expect_identical(heading(dep = b_1:b_2, type = "cat_table_html", translations = own), "Question")
  testthat::expect_identical(heading(dep = c_1:c_2, type = "int_table_html", translations = own), "Question")
})

testthat::test_that("a question with the text of another heading does not stop the table (saros.base#209)", {
  own <- list(table_heading_variable = "Question")
  headings <- function(data, ...) {
    names(makeme(data = data, translations = own, ...))
  }
  # That of the independent variable, and that of a column of the table
  out <- headings(with_labels(b_1 = "Gender - A", b_2 = "Gender - B"), dep = b_1:b_2, indep = x1_sex, type = "cat_table_html")
  testthat::expect_identical(out[1:2], c("Question", "Gender"))
  out <- headings(with_labels(b_1 = "Total (N) - A", b_2 = "Total (N) - B"), dep = b_1:b_2, type = "cat_table_html")
  testthat::expect_identical(out[c(1, length(out))], c("Question", "Total (N)"))
  out <- headings(with_labels(c_1 = "Mean - A", c_2 = "Mean - B"), dep = c_1:c_2, type = "int_table_html")
  testthat::expect_identical(out[1], "Question")
  testthat::expect_identical(anyDuplicated(out), 0L)
  # In a table of numbers the independent variable gives way, as before
  out <- headings(with_labels(c_1 = "Gender - A", c_2 = "Gender - B"), dep = c_1:c_2, indep = x1_sex, type = "int_table_html")
  testthat::expect_identical(out[1:2], c("Gender", "Gender (indep)"))
  out <- headings(with_labels(open_comments = "Gender"), dep = open_comments, indep = x1_sex, type = "chr_table_html")
  testthat::expect_identical(out, c("Gender", "x1_sex"))
})
