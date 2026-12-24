# The questions come in the order of the data by default, at the top of a
# figure and in the first row of a table alike. The default of `descend` is
# NULL: FALSE for the sorts by position, label and name, TRUE for a sort by
# a value. Before, the default TRUE put the last question first (#740).

data_order_740 <- c("Beijing", "Brussels", "Budapest") # b_1, b_2, b_3

# The questions from the top of a horizontal bar chart down
chart_order_740 <- function(p) {
  b <- ggplot2::ggplot_build(p)
  # After coord_flip(), the questions are on the vertical axis, bottom first
  rev(b$layout$panel_params[[1]]$y$get_labels())
}

table_order_740 <- function(t) unique(as.character(t$.variable_label))

test_that("the questions come in the order of the data by default (#740)", {
  t <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html", table_main_question_as_header = FALSE)
  expect_equal(table_order_740(t), data_order_740)
  p <- makeme(ex_survey, dep = b_1:b_3)
  expect_equal(chart_order_740(p), data_order_740)
  t <- makeme(ex_survey, dep = b_1:b_3, indep = x1_sex, type = "cat_table_html", table_main_question_as_header = FALSE)
  expect_equal(table_order_740(t), data_order_740)
})

test_that("the top of the chart is the first row of the table, and descend reverses both (#740)", {
  settings <- list(
    list(),
    list(descend = TRUE),
    list(descend = FALSE),
    list(sort_dep_by = ".top"),
    list(sort_dep_by = ".top", descend = FALSE),
    list(sort_dep_by = ".variable_label"),
    list(sort_dep_by = ".variable_label", descend = TRUE)
  )
  for (s in settings) {
    t <- do.call(
      makeme,
      c(list(data = ex_survey, dep = quote(b_1:b_3), type = "cat_table_html", table_main_question_as_header = FALSE), s)
    )
    p <- do.call(makeme, c(list(data = ex_survey, dep = quote(b_1:b_3)), s))
    expect_equal(chart_order_740(p), table_order_740(t), info = deparse(s))
  }
  default <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html", table_main_question_as_header = FALSE)
  reversed <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html", table_main_question_as_header = FALSE, descend = TRUE)
  expect_equal(table_order_740(reversed), rev(table_order_740(default)))
})

test_that("a sort by a value still puts the largest first by default (#740)", {
  for (s in list(".top", ".upper", ".mean", c("A lot", "A bit"))) {
    default <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html", table_main_question_as_header = FALSE, sort_dep_by = s)
    largest_first <- makeme(
      ex_survey,
      dep = b_1:b_3,
      type = "cat_table_html",
      table_main_question_as_header = FALSE,
      sort_dep_by = s,
      descend = TRUE
    )
    expect_identical(default, largest_first, info = paste(s, collapse = "+"))
  }
})

test_that("descend_indep does not set the direction of the questions (#740)", {
  # A NULL setting is left out of the arguments, and `args$descend` matched
  # `descend_indep` partially
  t <- makeme(
    ex_survey,
    dep = b_1:b_3,
    indep = x1_sex,
    type = "cat_table_html",
    table_main_question_as_header = FALSE,
    descend_indep = TRUE
  )
  expect_equal(table_order_740(t), data_order_740)
  expect_equal(unique(as.character(t[[2]])), c("Females", "Males"))
})

test_that("resolve_descend() resolves NULL by the sort (#740)", {
  expect_false(resolve_descend(NULL, ".variable_position"))
  expect_false(resolve_descend(NULL, ".variable_label"))
  expect_false(resolve_descend(NULL, ".variable_name"))
  expect_true(resolve_descend(NULL, ".top"))
  expect_true(resolve_descend(NULL, c("A lot", "A bit")))
  expect_true(resolve_descend(TRUE, ".variable_position"))
  expect_false(resolve_descend(FALSE, ".top"))
})

test_that("descend takes NULL, TRUE or FALSE (#740)", {
  expect_no_error(makeme(ex_survey, dep = b_1:b_3, descend = NULL))
  expect_error(
    makeme(ex_survey, dep = b_1:b_3, descend = "yes"),
    "descend"
  )
})
