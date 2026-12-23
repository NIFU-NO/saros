# make_content() for the HTML plots stopped when there was nothing to draw
# (#770). makeme() returns data.frame() before it gets there, as the Word
# types do since #736.

test_that("the HTML plots give an empty data frame without anything to draw (#770)", {
  expect_identical(
    saros::make_content("cat_plot_html", data_summary = data.frame()),
    data.frame()
  )
  # int_plot_html draws from the answers in `data`, not from the summary
  expect_identical(
    saros::make_content(
      "int_plot_html",
      data_summary = data.frame(),
      data = ex_survey[0, ],
      dep = "c_1"
    ),
    data.frame()
  )
  expect_identical(
    saros::make_content("int_plot_html", data_summary = data.frame()),
    data.frame()
  )
})

test_that("every built-in plot type gives the same for an empty summary (#770)", {
  for (type in c("cat_plot_html", "int_plot_html", "cat_plot_docx", "int_plot_docx")) {
    expect_identical(
      saros::make_content(type, data_summary = data.frame()),
      data.frame(),
      info = type
    )
  }
})

test_that("an HTML plot with answers is still drawn (#770)", {
  expect_true(ggplot2::is_ggplot(makeme(ex_survey, dep = b_1:b_2)))
  expect_true(ggplot2::is_ggplot(makeme(ex_survey, dep = c_1:c_2, type = "int_plot_html")))
})
