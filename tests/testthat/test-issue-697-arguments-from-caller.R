# check_options() evaluated the arguments of a call in the frames of the
# stack, innermost first. Its own frame sees the search path, so a variable
# of the caller lost to a function of the same name, such as ggplot2's
# theme_set() or base log() (#697).

# A function that reads its arguments as the exported functions do
with_options <- function(x = NULL, y = NULL) {
  saros:::check_options(
    call = match.call(),
    defaults_env = list(),
    default_values = formals(with_options),
    ignore_args = character()
  )
}

testthat::test_that("a variable of the caller wins over a function of the same name", {
  f <- function() {
    colours <- c("#111111", "#222222")
    log <- "hide-log.csv"
    with_options(x = colours, y = log)
  }
  out <- f()
  # Not grDevices::colours() and base::log(), which every frame can see
  testthat::expect_equal(out$x, c("#111111", "#222222"))
  testthat::expect_equal(out$y, "hide-log.csv")
})

testthat::test_that("a function is still found when no variable has its name", {
  f <- function() {
    with_options(x = toupper)
  }
  testthat::expect_identical(f()$x, toupper)
})

testthat::test_that("an expression is evaluated where the call was written", {
  f <- function() {
    n <- 2
    with_options(x = n + 1, y = paste0("n", n))
  }
  out <- f()
  testthat::expect_equal(out$x, 3)
  testthat::expect_equal(out$y, "n2")
})

testthat::test_that("makeme() takes the caller's variable, also with ggplot2 attached", {
  withr::local_package("ggplot2")
  # The example of #697: theme_set() is a function of ggplot2
  f <- function() {
    theme_set <- list(by_total = "Hele utvalget")
    makeme(
      data = ex_survey,
      dep = b_1,
      indep = x1_sex,
      type = "cat_table_html",
      totals = TRUE,
      translations = theme_set
    )
  }
  out <- f()
  # The first column holds the categories of x1_sex, and the total row
  testthat::expect_true("Hele utvalget" %in% as.character(out[[1]]))

  # round() is a function of base
  g <- function() {
    round <- 1
    makeme(
      data = ex_survey,
      dep = b_1,
      type = "cat_table_html",
      digits = round
    )
  }
  testthat::expect_identical(
    g(),
    makeme(data = ex_survey, dep = b_1, type = "cat_table_html", digits = 1)
  )
})

testthat::test_that("make_link() takes the caller's variable, for a data frame and a list", {
  folder <- withr::local_tempdir()
  # A wrong folder is "." (the default): keep such files out of the tests
  withr::local_dir(withr::local_tempdir())
  # dir() is a function of base
  f <- function() {
    dir <- folder
    make_link(data.frame(x = 1), folder = dir)
  }
  f()
  testthat::expect_length(list.files(folder), 1)

  # On a list, make_link() calls itself for each element
  g <- function() {
    dir <- folder
    make_link(list(a = data.frame(x = 2), b = data.frame(x = 3)), folder = dir)
  }
  g()
  testthat::expect_length(list.files(folder), 3)
  testthat::expect_length(list.files("."), 0)
})

testthat::test_that("fig_height_h_barchart2() takes the arguments its generic passes on", {
  p <- makeme(data = ex_survey, dep = b_1:b_3)
  # Without a maximum the height is more than 1
  testthat::expect_gt(fig_height_h_barchart2(p, max = 20, min = 0), 1)

  f <- function() {
    max <- 1
    fig_height_h_barchart2(p, max = max, min = 0)
  }
  testthat::expect_equal(f(), 1)

  # The generic passes `max` on through its `...`, as ..1. That refers to
  # the dots of the generic, not to those of a function that calls it.
  g <- function(p, ...) fig_height_h_barchart2(p, max = 1, ...)
  testthat::expect_equal(g(p, min = 0), 1)
})
