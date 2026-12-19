# Regression guard for #648: ?makeme stated ten defaults that were not the
# defaults of makeme(). It had happened before, one argument at a time:
# `descend` (#493), `crowd` (#622), `hide_label_if_prop_below` (#641). This
# compares every stated default with the formals, so that a changed default
# fails here until its documentation follows.

testthat::test_that("the default reader sees what a page states", {
  # Guards the guard, with the forms the pages use: a quoted string with a
  # space in it, NULL, a number, a logical, one item for two arguments, and
  # an argument without a stated default.
  rd_text <- c(
    "\\name{f}\\alias{f}\\title{f}\\usage{f()}\\description{d}",
    "\\arguments{",
    "\\item{sep}{\\verb{scalar<character>} // \\emph{default:} \\code{\" - \"} (\\code{optional})",
    "",
    "Separator.}",
    "\\item{colour}{\\verb{scalar<character>} // \\emph{default:} \\code{NULL} (\\code{optional})}",
    "\\item{width,height}{\\verb{scalar<integer>} // \\emph{default:} \\code{25} (\\code{optional})}",
    "\\item{flag}{\\verb{scalar<logical>} // \\emph{default:} \\code{TRUE}",
    "",
    "Whether to.}",
    "\\item{data}{A data frame.}",
    "}"
  )
  file <- withr::local_tempfile(fileext = ".Rd")
  writeLines(rd_text, file)
  docs <- documented_defaults(tools::parse_Rd(file))

  testthat::expect_identical(
    docs$argument,
    c("sep", "colour", "width", "height", "flag")
  )
  testthat::expect_identical(
    docs$documented,
    c("\" - \"", "NULL", "25", "25", "TRUE")
  )
})

testthat::test_that("a default is the whole vector, or the first of the choices", {
  testthat::expect_true(same_default("auto", c("auto", "cat_plot_html")))
  testthat::expect_true(same_default(c("a", "b"), c("a", "b")))
  testthat::expect_false(same_default("b", c("a", "b")))
  testthat::expect_true(same_default(0L, 0))
  testthat::expect_false(same_default(20, 25))
  testthat::expect_false(same_default(NULL, "grey"))
  testthat::expect_false(same_default(FALSE, TRUE))
})

testthat::test_that("every default that ?makeme states is the default of makeme()", {
  docs <- compare_documented_defaults(makeme, "makeme")

  # Anti-vacuity: the page states most defaults, among them the ten of #648,
  # and every argument it names is an argument of makeme().
  testthat::expect_gte(nrow(docs), 50L)
  testthat::expect_true(all(docs$argument %in% names(formals(makeme))))
  testthat::expect_true(all(
    c(
      "data_label", "hide_axis_text_if_single_variable", "label_separator",
      "colour_na", "table_wide", "plot_height", "x_axis_label_width",
      "strip_width", "main_font_size", "label_font_size"
    ) %in% docs$argument
  ))

  wrong <- docs[!docs$same, c("argument", "documented", "actual")]
  testthat::expect_identical(
    nrow(wrong),
    0L,
    info = paste(
      sprintf("%s: documented %s, is %s", wrong$argument, wrong$documented, wrong$actual),
      collapse = "\n"
    )
  )
})
