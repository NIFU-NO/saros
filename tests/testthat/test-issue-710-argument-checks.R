# The exported functions besides makeme() check their arguments, with the
# message of #641: the argument, what it must be, and what was supplied (#710)

# The error of `expr`, which must name `fn` as its call
error_of <- function(expr, fn) {
  cnd <- rlang::catch_cnd(expr, classes = "error")
  testthat::expect_s3_class(cnd, "rlang_error")
  testthat::expect_identical(rlang::call_name(cnd$call), fn)
  cli::ansi_strip(conditionMessage(cnd))
}

testthat::test_that("each call of #710 stops with the argument and what it must be", {
  withr::local_dir(withr::local_tempdir())
  p <- saros::makeme(data = saros::ex_survey, dep = b_1:b_2)
  x <- utils::head(mtcars)

  cases <- list(
    list(quote(saros::make_link(x, folder = 3)), "make_link", "`folder` must be a string, or `NULL`"),
    list(quote(saros::make_link(p, file_suffix = 3)), "make_link", "`file_suffix` must be a string"),
    list(quote(saros::n_range2(p, glue_template_1 = 3)), "n_range2.ggplot", "`glue_template_1` must be a string"),
    list(quote(saros::n_range(1)), "n_range", "`data` must be a data frame"),
    list(quote(saros::get_fig_title_suffix_from_ggplot(1)), "get_fig_title_suffix_from_ggplot", "`plot` must be an output of `makeme()`"),
    list(quote(saros::get_fig_title_suffix_from_ggplot(p, save = "yes")), "get_fig_title_suffix_from_ggplot", "`save` must be `TRUE` or `FALSE`"),
    list(quote(saros::get_dep_label_prefix(1)), "get_dep_label_prefix", "`obj` must be an output of `makeme()`"),
    list(quote(saros::girafe(1)), "girafe", "`ggobj` must be a ggplot2 object"),
    list(quote(saros::global_settings_set(new = 1)), "global_settings_set", "`new` must be a named list"),
    list(quote(saros::check_quarto_website_index(1)), "check_quarto_website_index", "`path` must be a string"),
    list(quote(saros::ggsaver(1, "x.png")), "ggsaver", "`plot` must be a ggplot2 object"),
    list(quote(saros::crowd_output(1)), "crowd_output", "`plot_list` must be a list of plots or tables")
  )
  for (case in cases) {
    msg <- error_of(eval(case[[1]]), case[[2]])
    testthat::expect_true(
      startsWith(msg, case[[3]]),
      info = paste(deparse(case[[1]]), "gave:", msg)
    )
    testthat::expect_match(msg, "You supplied", info = deparse(case[[1]]))
    testthat::expect_no_match(msg, "write access", info = deparse(case[[1]]))
  }
  # Nothing written: the file and the folder were not used
  testthat::expect_identical(list.files(all.files = TRUE, no.. = TRUE), character())
})

testthat::test_that("an argument that global_settings_set() can set says so", {
  p <- saros::makeme(data = saros::ex_survey, dep = b_1:b_2)
  msg <- error_of(saros::n_range2(p, glue_template_2 = NA), "n_range2.ggplot")
  testthat::expect_match(msg, "global_settings_set()", fixed = TRUE)

  saros::global_settings_set(
    new = list(folder = 3),
    fn_name = "make_link",
    quiet = TRUE
  )
  withr::defer(saros::global_settings_reset(fn_name = "make_link", quiet = TRUE))
  msg <- error_of(saros::make_link(utils::head(mtcars)), "make_link")
  testthat::expect_match(msg, "`folder` must be a string")
  testthat::expect_match(msg, "global_settings_set()", fixed = TRUE)

  # An argument that cannot be set that way does not
  msg <- error_of(saros::ggsaver(1, "x.png"), "ggsaver")
  testthat::expect_no_match(msg, "global_settings_set")
})

testthat::test_that("what makeme() returns when it hides everything still passes", {
  withr::local_dir(withr::local_tempdir())
  empty <- data.frame()

  testthat::expect_identical(saros::girafe(ggobj = empty), data.frame())
  testthat::expect_identical(saros::girafe(ggobj = NULL), data.frame())
  testthat::expect_equal(
    as.character(saros::get_fig_title_suffix_from_ggplot(empty)),
    ""
  )
  testthat::expect_equal(
    as.character(saros::get_fig_title_suffix_from_ggplot(NULL)),
    ""
  )
  testthat::expect_identical(saros::get_dep_label_prefix(empty), "")
  testthat::expect_match(
    as.character(saros::make_link(empty)),
    "^\\[download figure data\\]\\(\\./[0-9a-f]+\\.csv\\)$"
  )
  testthat::expect_warning(
    testthat::expect_null(saros::make_link(empty$data)),
    "should not be NULL"
  )
})

testthat::test_that("the documented defaults NULL still mean the working directory and no prefix", {
  withr::local_dir(withr::local_tempdir())
  link <- saros::make_link(
    utils::head(mtcars),
    folder = NULL,
    file_prefix = NULL
  )
  testthat::expect_match(as.character(link), "\\(\\./[0-9a-f]+\\.csv\\)$")
  testthat::expect_length(list.files(pattern = "\\.csv$"), 1L)
})

testthat::test_that("safe_file_write() asks about write access only for an error of the file system", {
  # An error of the writing function: no guess about access
  msg <- cli::ansi_strip(conditionMessage(rlang::catch_cnd(
    saros:::safe_file_write(stop("not a ggplot"), path = file.path(tempdir(), "a.png")),
    classes = "error"
  )))
  testthat::expect_match(msg, "Cannot save to")
  testthat::expect_no_match(msg, "write access")

  # A folder that does not exist
  path <- file.path(withr::local_tempdir(), "nope", "a.txt")
  msg <- cli::ansi_strip(conditionMessage(rlang::catch_cnd(
    saros:::safe_file_write(suppressWarnings(writeLines("a", path)), path = path),
    classes = "error"
  )))
  testthat::expect_match(msg, "does not exist")
  testthat::expect_match(msg, "write access")

  # An error that says it is about access
  msg <- cli::ansi_strip(conditionMessage(rlang::catch_cnd(
    saros:::safe_file_write(
      stop("cannot open file 'a.txt': Permission denied"),
      path = file.path(tempdir(), "a.txt")
    ),
    classes = "error"
  )))
  testthat::expect_match(msg, "write access")
})

testthat::test_that("other arguments of the checked functions are checked too", {
  p <- saros::makeme(data = saros::ex_survey, dep = b_1:b_2)
  testthat::expect_error(saros::global_settings_set(new = list(1)), "`new` must be a named list")
  testthat::expect_error(saros::global_settings_set(new = list(), quiet = "no"), "`quiet` must be `TRUE` or `FALSE`")
  testthat::expect_error(saros::check_quarto_website_index(".", quiet = 1), "`quiet` must be `TRUE` or `FALSE`")
  testthat::expect_error(saros::ggsaver(p, 1), "`filename` must be a string")
  testthat::expect_error(saros::crowd_output(list(p), path = 1), "`path` must be a string")
  testthat::expect_error(saros::make_link(p$data, save_fn = "write.csv"), "`save_fn` must be a function")
  testthat::expect_error(saros::get_fig_title_suffix_from_ggplot(p, sep = 1), "`sep` must be a string")
  testthat::expect_error(saros::get_fig_title_suffix_from_ggplot(p, save_fns = "x"), "`save_fns` must be a function or a list of functions")
  testthat::expect_error(
    saros::n_range(saros::ex_survey, dep = b_1, glue_template_2 = 2),
    "`glue_template_2` must be a string"
  )
})
