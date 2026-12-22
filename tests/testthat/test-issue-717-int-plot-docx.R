# "int_plot_docx" was a choice of `type` without a method, and the error
# read as if a package were missing (#717)

test_that("int_plot_docx is not a type of makeme() (#717)", {
  expect_false("int_plot_docx" %in% eval(formals(makeme)$type))
  expect_false("int_plot_docx" %in% get_makeme_types())
})

test_that("an unknown type names the types there are (#717)", {
  err <- expect_error(
    makeme(ex_survey, dep = c_1, type = "int_plot_docx"),
    "Invalid make_content-type: int_plot_docx"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  for (type in c("int_plot_html", "cat_plot_docx", "chr_table_docx")) {
    expect_match(msg, type, fixed = TRUE)
  }
  expect_match(msg, "make_content.int_plot_docx()", fixed = TRUE)
  expect_no_match(msg, "registererd", fixed = TRUE)
})
