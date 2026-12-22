# "int_plot_docx" was a choice of `type` without a method, and the error
# read as if a package were missing. It is now the figure of int_plot_html,
# as a picture in Word: a box plot of Word's own would store every answer in
# the document (#717).

docx_parts_717 <- function(path) {
  utils::unzip(path, list = TRUE)$Name
}

test_that("int_plot_docx returns the figure of int_plot_html (#717)", {
  expect_true("int_plot_docx" %in% get_makeme_types())
  docx <- makeme(ex_survey, dep = c_1:c_2, indep = x1_sex, type = "int_plot_docx")
  html <- makeme(ex_survey, dep = c_1:c_2, indep = x1_sex, type = "int_plot_html")
  expect_true(ggplot2::is_ggplot(docx))
  expect_equal(ggplot2::ggplot_build(docx)$data, ggplot2::ggplot_build(html)$data)
  expect_equal(get_dep_label_prefix(docx), get_dep_label_prefix(html))
})

test_that("int_plot_docx puts a picture in Word, without the answers (#717)", {
  doc <- makeme(
    ex_survey,
    dep = c_1:c_2,
    type = "int_plot_docx",
    docx_return_object = FALSE
  )
  expect_s3_class(doc, "rdocx")

  path <- withr::local_tempfile(fileext = ".docx")
  makeme(
    ex_survey,
    dep = c_1:c_2,
    type = "int_plot_docx",
    docx_return_object = FALSE,
    path = path,
    plot_height = 4
  )
  parts <- docx_parts_717(path)
  expect_length(grep("^word/media/", parts), 1)
  expect_length(grep("^word/(charts|embeddings)/", parts), 0)
})

test_that("crowd_plots_as_docx() takes the figures of int_plot_docx (#717)", {
  plots <- makeme(
    ex_survey,
    dep = c_1:c_2,
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    type = "int_plot_docx"
  )
  officer_plots <- crowd_plots_as_officer(plots)
  expect_equal(officer_plots$n_plots, 2L)
  expect_equal(
    officer_plots$metadata[[1]]$dep_label_prefix,
    get_dep_label_prefix(plots[[1]])
  )

  path <- withr::local_tempfile(fileext = ".docx")
  crowd_plots_as_docx(plots, path = path)
  expect_length(grep("^word/media/", docx_parts_717(path)), 2)

  # Charts of cat_plot_docx and figures of int_plot_docx in one document
  mixed <- list(
    Charts = makeme(ex_survey, dep = b_1:b_3, type = "cat_plot_docx"),
    Figures = plots[[1]]
  )
  crowd_plots_as_docx(mixed, path = path)
  parts <- docx_parts_717(path)
  expect_length(grep("^word/media/", parts), 1)
  expect_length(grep("^word/charts/chart[^/]*\\.xml$", parts), 1)
})

test_that("an unknown type names the types there are (#717)", {
  err <- expect_error(
    makeme(ex_survey, dep = c_1, type = "int_plot_pptx"),
    "Invalid make_content-type: int_plot_pptx"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  for (type in c("int_plot_html", "int_plot_docx", "cat_plot_docx")) {
    expect_match(msg, type, fixed = TRUE)
  }
  expect_match(msg, "make_content.int_plot_pptx()", fixed = TRUE)
  expect_no_match(msg, "registererd", fixed = TRUE)
})
