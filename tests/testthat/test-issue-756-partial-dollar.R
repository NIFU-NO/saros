# Two `$` reads matched a longer name partially when their own was absent
# (#756). Found by the check for partial matching in #753.

testthat::test_that("get_fig_title_suffix_from_ggplot(save = NULL) names NULL (#756)", {
  p <- makeme(ex_survey, dep = b_1:b_3)
  # `NULL` drops `save` from the arguments, and `args$save` read `save_fns`,
  # a list
  msg <- tryCatch(
    get_fig_title_suffix_from_ggplot(p, save = NULL),
    error = function(e) cli::ansi_strip(conditionMessage(e))
  )
  testthat::expect_match(msg, "`save` must be `TRUE` or `FALSE`", fixed = TRUE)
  testthat::expect_match(msg, "You supplied NULL", fixed = TRUE)
  testthat::expect_no_match(msg, "a list", fixed = TRUE)
})

testthat::test_that("make_content(chr_table_html) does not take data_summary for data (#756)", {
  withr::local_options(warnPartialMatchDollar = TRUE)
  # A summary that, read as the data, would give a table of one answer
  summary <- data.frame(open_comments = "An answer")
  out <- testthat::expect_no_warning(
    make_content(
      structure("chr_table_html", class = "chr_table_html"),
      data_summary = summary,
      dep = "open_comments"
    )
  )
  testthat::expect_identical(out, data.frame())
})
