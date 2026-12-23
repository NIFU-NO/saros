# crowd_plots_as_docx(chart_width = , chart_height = ) were in inches, and
# makeme(plot_height = ) is in centimetres since #758. plot_width and
# plot_height are in centimetres, and the old names stop (#769).

docx_extents <- function(path) {
  dir <- withr::local_tempdir()
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  xml <- paste(readLines(file.path(dir, "word/document.xml"), warn = FALSE), collapse = "")
  m <- regmatches(xml, gregexpr('<wp:extent cx="[0-9]+" cy="[0-9]+"', xml))[[1]]
  data.frame(
    cx = as.numeric(sub('.*cx="([0-9]+)".*', "\\1", m)),
    cy = as.numeric(sub('.*cy="([0-9]+)".*', "\\1", m))
  )
}

crowd_charts <- function(type = "cat_plot_docx") {
  dep <- if (type == "int_plot_docx") c("c_1", "c_2") else c("b_1", "b_2")
  do.call(makeme, list(
    data = ex_survey,
    dep = dep,
    type = type,
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A"
  ))
}

test_that("plot_width and plot_height are in centimetres (#769)", {
  for (type in c("cat_plot_docx", "int_plot_docx")) {
    path <- withr::local_tempfile(fileext = ".docx")
    crowd_plots_as_docx(crowd_charts(type), path = path, plot_width = 12, plot_height = 8)
    ext <- docx_extents(path)
    expect_equal(nrow(ext), 2, info = type)
    expect_equal(ext$cx, rep(12 * 360000, 2), info = type)
    expect_equal(ext$cy, rep(8 * 360000, 2), info = type)
  }
})

test_that("NULL is still the text area of the page (#769)", {
  path <- withr::local_tempfile(fileext = ".docx")
  crowd_plots_as_docx(crowd_charts(), path = path)
  dims <- get_docx_dims(officer::read_docx())
  ext <- docx_extents(path)
  expect_true(all(abs(ext$cx - dims[["w"]] * 914400) <= 1))
  expect_true(all(abs(ext$cy - dims[["h"]] * 914400) <= 1))
})

test_that("chart_width and chart_height stop and point to plot_width and plot_height (#769)", {
  plots <- crowd_charts()
  path <- withr::local_tempfile(fileext = ".docx")
  msg <- function(...) {
    tryCatch(
      crowd_plots_as_docx(plots, path = path, ...),
      error = function(e) cli::ansi_strip(conditionMessage(e))
    )
  }
  m <- msg(chart_width = 6)
  expect_match(m, "`chart_width` is not an argument", fixed = TRUE)
  expect_match(m, "`plot_width` and `plot_height`, in centimetres", fixed = TRUE)
  expect_match(m, "multiply by 2.54", fixed = TRUE)
  expect_match(m, "NIFU-NO/saros@v1", fixed = TRUE)
  expect_match(msg(chart_width = 6, chart_height = 4), "`chart_width` and `chart_height` are not arguments", fixed = TRUE)
  expect_false(file.exists(path))
  # A call by position, as 1.x took them, stops too
  expect_error(
    crowd_plots_as_docx(plots, path, NULL, "heading 2", "Normal", TRUE, 6, 4),
    "chart_width"
  )
})

test_that("crowd_output() passes plot_width and plot_height on (#769)", {
  path <- withr::local_tempfile(fileext = ".docx")
  crowd_output(crowd_charts(), path = path, force_format = "docx", plot_width = 10, plot_height = 5)
  ext <- docx_extents(path)
  expect_equal(ext$cx, rep(10 * 360000, 2))
  expect_equal(ext$cy, rep(5 * 360000, 2))
})
