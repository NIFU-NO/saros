# A setting of NULL gave the default of the argument instead, although
# ?global_settings_set says that NULL elements become NULL settings (#768)

docx_extent_cy <- function(path) {
  dir <- withr::local_tempdir()
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  xml <- paste(readLines(file.path(dir, "word/document.xml"), warn = FALSE), collapse = "")
  as.numeric(sub('.*<wp:extent cx="[0-9]+" cy="([0-9]+)".*', "\\1", xml))
}

test_that("a NULL setting is used, not the default (#768)", {
  withr::defer(global_settings_reset(quiet = TRUE))
  global_settings_set(list(plot_height = NULL), quiet = TRUE)
  path <- withr::local_tempfile(fileext = ".docx")
  makeme(ex_survey, dep = b_1:b_2, type = "cat_plot_docx", docx_path = path)
  # plot_height = NULL is the height of the text area of the page (#758)
  text_area_in <- get_docx_dims(officer::read_docx())[["h"]]
  expect_lte(abs(docx_extent_cy(path) - text_area_in * 914400), 1)
})

test_that("null_deletes = TRUE removes the setting, so the default is used (#768)", {
  withr::defer(global_settings_reset(quiet = TRUE))
  global_settings_set(list(plot_height = 4), quiet = TRUE)
  global_settings_set(list(plot_height = NULL), quiet = TRUE, null_deletes = TRUE)
  expect_false("plot_height" %in% names(global_settings_get()))
  path <- withr::local_tempfile(fileext = ".docx")
  makeme(ex_survey, dep = b_1:b_2, type = "cat_plot_docx", docx_path = path)
  expect_equal(docx_extent_cy(path), 15 * 360000)
})

test_that("a NULL setting where NULL is not allowed stops and names the setting (#768)", {
  withr::defer(global_settings_reset(quiet = TRUE))
  global_settings_set(list(showNA = NULL), quiet = TRUE)
  msg <- tryCatch(
    makeme(ex_survey, dep = b_1),
    error = function(e) cli::ansi_strip(conditionMessage(e))
  )
  expect_match(msg, "`showNA` must be", fixed = TRUE)
  expect_match(msg, "You supplied NULL", fixed = TRUE)
  expect_match(msg, "global_settings_set()", fixed = TRUE)
})

test_that("get_argument_value() takes the call, then the setting, then the default (#768)", {
  call <- quote(f(a = 1))
  formals_list <- list(a = 0, b = 2, c = 3)
  settings <- list(a = 5, b = NULL)
  expect_identical(get_argument_value("a", call, settings, formals_list), 1)
  expect_null(get_argument_value("b", call, settings, formals_list))
  expect_identical(get_argument_value("c", call, settings, formals_list), 3)
  expect_identical(get_argument_value("c", call, NULL, formals_list), 3)
})
