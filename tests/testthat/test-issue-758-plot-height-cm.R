# makeme(plot_height = ) was passed on as inches, so the default 15 made a
# Word chart 38.1 cm tall (#758). It is now in centimetres, and NULL is the
# height of the text area of a page.

# The height, in EMU, of the chart or picture in a Word document. An inch is
# 914 400 EMU and a centimetre 360 000.
docx_extent_cy <- function(path) {
  dir <- withr::local_tempdir()
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  xml <- paste(readLines(file.path(dir, "word/document.xml"), warn = FALSE), collapse = "")
  m <- regmatches(xml, regexpr('<wp:extent cx="[0-9]+" cy="[0-9]+"', xml))
  as.numeric(sub('.*cy="([0-9]+)"', "\\1", m))
}

write_chart <- function(type, ...) {
  dep <- if (type == "int_plot_docx") c("c_1", "c_2") else c("b_1", "b_2")
  path <- withr::local_tempfile(fileext = ".docx", .local_envir = parent.frame())
  do.call(makeme, list(data = ex_survey, dep = dep, type = type, docx_path = path, ...))
  path
}

docx_types <- c("cat_plot_docx", "int_plot_docx")

testthat::test_that("plot_height is in centimetres, 15 by default (#758)", {
  for (type in docx_types) {
    testthat::expect_equal(docx_extent_cy(write_chart(type)), 15 * 360000, info = type)
    testthat::expect_equal(
      docx_extent_cy(write_chart(type, plot_height = 4)),
      4 * 360000,
      info = type
    )
  }
})

testthat::test_that("plot_height = NULL is the height of the text area (#758)", {
  text_area_in <- get_docx_dims(officer::read_docx())[["h"]]
  for (type in docx_types) {
    # Within one EMU, as officer rounds the extent to a whole number
    testthat::expect_lte(
      abs(docx_extent_cy(write_chart(type, plot_height = NULL)) - text_area_in * 914400),
      1
    )
  }
})

testthat::test_that("docx_plot_height() converts centimetres to inches (#758)", {
  doc <- officer::read_docx()
  testthat::expect_equal(docx_plot_height(2.54, doc), 1)
  testthat::expect_equal(docx_plot_height(15, doc), 15 / 2.54)
  testthat::expect_equal(docx_plot_height(NULL, doc), get_docx_dims(doc)[["h"]])
})

testthat::test_that("plot_height must be a number or NULL (#758)", {
  testthat::expect_error(
    makeme(ex_survey, dep = b_1, type = "cat_plot_docx", plot_height = "tall"),
    "plot_height"
  )
})
