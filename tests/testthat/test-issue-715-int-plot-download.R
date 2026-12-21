# The data of an int_plot_html plot holds the answer of each respondent, with
# their group of indep. make_link(data = p$data) and
# crowd_plots_as_tabset(save = TRUE) wrote it as the figure's download. They
# now write the statistics of int_table_html for the same call (#715).

read_link <- function(link) {
  path <- sub("^.*\\]\\((.*)\\)$", "\\1", as.character(link))
  utils::read.csv(path, check.names = FALSE, row.names = 1)
}

test_that("make_link() writes the statistics of an int_plot_html figure, not its rows", {
  withr::local_dir(withr::local_tempdir())
  p <- makeme(ex_survey, dep = c_1:c_2, indep = x1_sex, type = "int_plot_html")
  tbl <- makeme(ex_survey, dep = c_1:c_2, indep = x1_sex, type = "int_table_html")
  # Positive control: the plot itself is drawn from the answers.
  expect_identical(nrow(p$data), 2L * nrow(ex_survey))
  expect_true(".value" %in% names(p$data))

  csv <- read_link(make_link(data = p$data))
  expect_identical(nrow(csv), nrow(tbl))
  expect_false(".value" %in% names(csv))
  expect_equal(csv$N, tbl$N)
  expect_equal(csv$Mean, tbl$Mean)
  expect_identical(csv$Gender, as.character(tbl$Gender))
})

test_that("crowd_plots_as_tabset(save = TRUE) writes the statistics of each crowd", {
  withr::local_dir(withr::local_tempdir())
  plots <- makeme(
    ex_survey,
    dep = c_1:c_2, indep = x1_sex, type = "int_plot_html",
    crowd = c("target", "others"), mesos_var = "f_uni", mesos_group = "Uni of A"
  )
  tbls <- makeme(
    ex_survey,
    dep = c_1:c_2, indep = x1_sex, type = "int_table_html",
    crowd = c("target", "others"), mesos_var = "f_uni", mesos_group = "Uni of A"
  )
  expect_identical(names(plots), names(tbls))
  utils::capture.output(crowd_plots_as_tabset(plots, save = TRUE))
  files <- list.files(".", "[.]csv$")
  expect_length(files, length(plots))
  rows <- vapply(
    files,
    function(f) nrow(utils::read.csv(f)),
    integer(1)
  )
  expect_setequal(unname(rows), vapply(tbls, nrow, integer(1)))
  # Positive control: the target alone has more answers than that.
  expect_gt(nrow(plots[[1]]$data), max(rows))
  for (f in files) {
    expect_false(".value" %in% names(utils::read.csv(f, check.names = FALSE)))
  }
})

test_that("get_fig_title_suffix_from_ggplot(save = TRUE) writes the statistics", {
  withr::local_dir(withr::local_tempdir())
  p <- makeme(ex_survey, dep = c_1, type = "int_plot_html")
  tbl <- makeme(ex_survey, dep = c_1, type = "int_table_html")
  suffix <- get_fig_title_suffix_from_ggplot(
    p,
    save = TRUE,
    file_suffixes = ".csv",
    link_prefixes = "[CSV](",
    save_fns = list(utils::write.csv)
  )
  csv_link <- regmatches(suffix, regexpr("\\[CSV\\]\\([^)]+\\)", suffix))
  csv <- read_link(csv_link)
  expect_identical(nrow(csv), nrow(tbl))
  expect_equal(csv$Mean, tbl$Mean)
})

test_that("row-level plot data without its statistics is not written", {
  withr::local_dir(withr::local_tempdir())
  p <- makeme(ex_survey, dep = c_1, type = "int_plot_html")
  d <- p$data
  attr(d, "saros_download") <- NULL
  expect_error(make_link(data = d), "answer of each respondent")
  expect_length(list.files(".", "[.]csv$"), 0)
})

test_that("other data is written as before", {
  withr::local_dir(withr::local_tempdir())
  expect_identical(nrow(read_link(make_link(data = mtcars))), nrow(mtcars))
  p <- makeme(ex_survey, dep = b_1:b_2, type = "cat_plot_html")
  expect_identical(nrow(read_link(make_link(data = p$data))), nrow(p$data))
})
