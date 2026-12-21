# makeme() formats the "must be ..." texts of its argument checks only when a
# check fails: formatting all of them took a third or more of a call on
# small data (#708)

testthat::test_that("a valid makeme() call formats no check text", {
  format_inline <- cli::format_inline
  calls <- 0L
  testthat::local_mocked_bindings(
    format_inline = function(...) {
      calls <<- calls + 1L
      format_inline(...)
    },
    .package = "cli"
  )
  saros::makeme(data = saros::ex_survey, dep = b_1:b_3, indep = x1_sex, type = "cat_table_html")
  saros::makeme(
    data = saros::ex_survey,
    dep = b_1:b_3,
    crowd = c("target", "others", "all"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A"
  )
  testthat::expect_identical(calls, 0L)
})

testthat::test_that("each text that is formatted late still names the values", {
  check <- function(..., pattern) {
    err <- rlang::catch_cnd(
      saros::makeme(data = saros::ex_survey, dep = b_1:b_3, ...),
      classes = "error"
    )
    testthat::expect_s3_class(err, "rlang_error")
    msg <- cli::ansi_strip(conditionMessage(err))
    testthat::expect_match(msg, pattern, info = msg)
  }
  check(showNA = "sometimes", pattern = "`showNA` must be one of \"ifany\", \"always\", or \"never\"")
  check(data_label = "nothing", pattern = "`data_label` must be one of \"percentage_bare\", \"percentage\", \"proportion\"")
  check(data_label_position = "outside", pattern = "`data_label_position` must be one of ")
  check(hide_prop_numerator = "some", pattern = "must be one of \"valid\" or \"all\"")
  check(sort_dep_difference = "relative", pattern = "must be one of \"signed\" or \"absolute\"")
  check(theme_score = "median", pattern = "must be one of \"mean\" or \"share\"")
  check(cycle_display = "lines", pattern = "must be one of \"bars\" or \"panel\"")
  check(crowd = "everyone", pattern = "`crowd` must be one or more of \"target\", \"others\", \"parent\", and \"all\"")
  check(
    hide_for_all_crowds_if_hidden_for_crowd = "everyone",
    pattern = "must be `NULL`, or one or more of \"target\""
  )
  check(sort_dep_reference = "everyone", pattern = "must be `NULL` or one of \"target\", \"others\", \"parent\", or \"all\"")
  check(table_columns = "everything", pattern = "`table_columns` must be `NULL`, or some of \".*\", each once")
  check(side_columns = "everything", pattern = "`side_columns` must be `NULL`, or some of \".*\", each once")
})
