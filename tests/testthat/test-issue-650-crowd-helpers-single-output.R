# Regression guard for #650. The crowd helpers take a named list with one
# output for each crowd. Given one table, crowd_tables_as_tabset() made a tab
# for each column; given one Word chart, crowd_plots_as_docx() warned once
# for each field of the chart and wrote an empty file, and crowd_output()
# took the chart for a table and failed in officer. A list without names
# printed nothing, and a name that occurs twice gave the first output under
# both headings. A single output and a missing name now stop with an error,
# as a single plot to crowd_plots_as_tabset() always did.

# 30 respondents in school A (the target) and 20 in school B
crowd_data <- function() {
  d <- data.frame(
    school = factor(rep(c("A", "B"), c(30, 20))),
    q1 = factor(
      rep(c("Low", "High", "High", "Low", "High"), 10),
      levels = c("Low", "High"),
      ordered = TRUE
    )
  )
  attr(d$q1, "label") <- "How satisfied are you?"
  d
}

two_crowds <- function(...) {
  makeme(
    data = crowd_data(),
    dep = q1,
    crowd = c("target", "others"),
    mesos_var = "school",
    mesos_group = "A",
    ...
  )
}

single_output_hint <- "simplify_output = FALSE"

testthat::test_that("one table to crowd_tables_as_tabset() is an error", {
  tbl <- makeme(data = crowd_data(), dep = q1, type = "cat_table_html")
  testthat::expect_s3_class(tbl, "data.frame")

  err <- testthat::expect_error(
    testthat::capture_output(crowd_tables_as_tabset(tbl)),
    "must be a named list with one element for each crowd, not a single data frame",
    fixed = TRUE
  )
  testthat::expect_match(conditionMessage(err), single_output_hint, fixed = TRUE)
  testthat::expect_identical(rlang::call_name(err$call), "crowd_tables_as_tabset")
})

testthat::test_that("one plot or table to crowd_plots_as_tabset() is an error with the hint", {
  plot <- makeme(data = crowd_data(), dep = q1)
  err <- testthat::expect_error(
    crowd_plots_as_tabset(plot),
    "not a single ggplot",
    fixed = TRUE
  )
  testthat::expect_match(conditionMessage(err), single_output_hint, fixed = TRUE)

  tbl <- makeme(data = crowd_data(), dep = q1, type = "cat_table_html")
  testthat::expect_error(
    crowd_plots_as_tabset(tbl),
    "not a single data frame",
    fixed = TRUE
  )
})

testthat::test_that("what makeme() returns when no crowd is left still prints nothing", {
  none <- two_crowds(type = "cat_table_html", hide_for_crowd_if_valid_n_below = 35)
  testthat::expect_identical(dim(none), c(0L, 0L))
  out <- testthat::capture_output(result <- crowd_tables_as_tabset(none))
  testthat::expect_identical(out, "")
  testthat::expect_null(result)
  # Without a warning since #654: the hiding rules working
  testthat::expect_no_warning(crowd_plots_as_tabset(none))
})

testthat::test_that("an element without a name is an error that says which", {
  skip_if_not_installed("knitr")
  plots <- two_crowds()
  tbls <- two_crowds(type = "cat_table_html")

  testthat::expect_error(
    crowd_plots_as_tabset(unname(plots)),
    "Elements 1 and 2 have no name",
    fixed = TRUE
  )
  testthat::expect_error(
    testthat::capture_output(crowd_tables_as_tabset(unname(tbls))),
    "Elements 1 and 2 have no name",
    fixed = TRUE
  )
  testthat::expect_error(
    crowd_plots_as_tabset(stats::setNames(plots, c("Target", ""))),
    "Element 2 has no name",
    fixed = TRUE
  )
  testthat::expect_error(
    testthat::capture_output(
      crowd_tables_as_tabset(stats::setNames(tbls, c(NA, "Others")))
    ),
    "Element 1 has no name",
    fixed = TRUE
  )
})

testthat::test_that("a name that occurs twice shows each output once", {
  skip_if_not_installed("knitr")
  withr::local_dir(withr::local_tempdir())

  plots <- stats::setNames(two_crowds(), c("Group", "Group"))
  output <- utils::capture.output(crowd_plots_as_tabset(plots))
  testthat::expect_identical(sum(grepl("^##### Group$", output)), 2L)
  # The target has 30 respondents and the others 20
  testthat::expect_identical(sum(grepl("N = 30", output)), 1L)
  testthat::expect_identical(sum(grepl("N = 20", output)), 1L)

  tbls <- stats::setNames(two_crowds(type = "cat_table_html"), c("Group", "Group"))
  seen <- list()
  record <- function(x) {
    seen[[length(seen) + 1]] <<- x
    "printed"
  }
  testthat::capture_output(crowd_tables_as_tabset(tbls, table_fn = record))
  testthat::expect_identical(
    vapply(seen, function(x) x[["Total (N)"]][1], integer(1)),
    c(30L, 20L)
  )
})

testthat::test_that("named lists work as before", {
  skip_if_not_installed("knitr")
  withr::local_dir(withr::local_tempdir())

  output <- utils::capture.output(crowd_plots_as_tabset(two_crowds()))
  testthat::expect_identical(
    grep("^#####", output, value = TRUE),
    c("##### Target", "##### Others")
  )
  out <- testthat::capture_output(
    crowd_tables_as_tabset(two_crowds(type = "cat_table_html"))
  )
  testthat::expect_match(out, "##### Target", fixed = TRUE)
  testthat::expect_match(out, "##### Others", fixed = TRUE)
})

testthat::test_that("one Word chart is an error, and writes no file", {
  chart <- makeme(
    data = crowd_data(),
    dep = q1,
    type = "cat_plot_docx",
    docx_return_object = TRUE
  )
  testthat::expect_s3_class(chart, "ms_chart")
  dir <- withr::local_tempdir()

  testthat::expect_error(
    crowd_plots_as_officer(chart),
    "not a single mschart object",
    fixed = TRUE
  )
  path <- file.path(dir, "docx.docx")
  testthat::expect_error(
    crowd_plots_as_docx(chart, path = path),
    "not a single mschart object",
    fixed = TRUE
  )
  testthat::expect_false(file.exists(path))

  # crowd_output() took the chart for a table, because its first element is
  # a data frame, and failed in officer with `is.data.frame(x) is not TRUE`
  path <- file.path(dir, "output.docx")
  err <- testthat::expect_error(
    crowd_output(chart, path = path, force_format = "docx"),
    "not a single mschart object",
    fixed = TRUE
  )
  testthat::expect_match(conditionMessage(err), single_output_hint, fixed = TRUE)
  testthat::expect_false(file.exists(path))
})

testthat::test_that("crowd_output() routes what it is documented to take", {
  dir <- withr::local_tempdir()

  # A list of charts, to Word
  charts <- two_crowds(type = "cat_plot_docx", docx_return_object = TRUE)
  path <- file.path(dir, "charts.docx")
  crowd_output(charts, path = path, force_format = "docx")
  testthat::expect_true(file.exists(path))

  # A single table, to Word: written under the heading "table", as before
  tbl <- makeme(data = crowd_data(), dep = q1, type = "cat_table_html")
  path <- file.path(dir, "table.docx")
  crowd_output(tbl, path = path, force_format = "docx")
  testthat::expect_true(file.exists(path))

  # A single table, to HTML: the error of crowd_tables_as_tabset()
  testthat::expect_error(
    testthat::capture_output(crowd_output(tbl, force_format = "html")),
    "not a single data frame",
    fixed = TRUE
  )

  # A list of tables, to HTML
  out <- testthat::capture_output(
    crowd_output(two_crowds(type = "cat_table_html"), force_format = "html")
  )
  testthat::expect_match(out, "##### Others", fixed = TRUE)
})
