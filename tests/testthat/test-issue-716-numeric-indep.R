# A numeric indep stopped with misleading errors: "a mix of categorical and
# continuous variables" for a numeric dep, and "`f` must be a factor" from
# forcats for a categorical dep (#716).

test_that("a numeric dep by a numeric indep names both and points to #344", {
  for (type in c("auto", "int_plot_html", "int_table_html")) {
    err <- expect_error(
      makeme(ex_survey, dep = c_1, indep = c_2, type = type),
      class = "rlang_error"
    )
    msg <- cli::ansi_strip(conditionMessage(err))
    expect_match(msg, "cannot yet show a numeric `dep` by a numeric `indep`")
    expect_match(msg, "`c_1` (numeric)", fixed = TRUE)
    expect_match(msg, "`c_2` (numeric)", fixed = TRUE)
    expect_match(msg, "issues/344", fixed = TRUE)
    expect_no_match(msg, "mix of categorical")
  }
})

test_that("sigtest_table_html with two numeric variables points to #718", {
  err <- expect_error(
    makeme(ex_survey, dep = c_1, indep = c_2, type = "sigtest_table_html"),
    class = "rlang_error"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "cannot yet test a numeric `dep` against a numeric")
  expect_match(msg, "`c_1` (numeric)", fixed = TRUE)
  expect_match(msg, "issues/718", fixed = TRUE)
})

test_that("a categorical dep by a numeric or logical indep says indep must be categorical", {
  d <- ex_survey
  d$is_male <- d$x1_sex == "Males"
  for (type in c("cat_plot_html", "cat_table_html")) {
    for (indep in c("c_2", "is_male")) {
      err <- expect_error(
        makeme(d, dep = b_1, indep = tidyselect::all_of(indep), type = type),
        class = "rlang_error"
      )
      msg <- cli::ansi_strip(conditionMessage(err))
      expect_match(msg, "`indep` must be a factor or a character vector")
      expect_match(msg, paste0("`", indep, "`"), fixed = TRUE)
      expect_match(msg, "`b_1` (factor)", fixed = TRUE)
      expect_no_match(msg, "`f` must be")
    }
  }
})

test_that("sigtest_table_html still runs a categorical dep by a numeric indep", {
  # Its output is one row per value of `c_2` for now (#718), but it ran
  # before #716 and must not stop.
  out <- makeme(ex_survey, dep = b_1, indep = c_2, type = "sigtest_table_html")
  expect_s3_class(out, "data.frame")
  expect_true(all(out$.bi_test == "ANOVA"))
})

test_that("a factor indep still works with a numeric dep", {
  out <- makeme(ex_survey, dep = c_1, indep = x1_sex, type = "int_table_html")
  expect_s3_class(out, "data.frame")
  expect_gt(nrow(out), 0)
})

test_that("numeric and categorical deps together name both", {
  err <- expect_error(
    makeme(
      ex_survey,
      dep = c(b_1, c_1),
      indep = x1_sex,
      type = "sigtest_table_html"
    ),
    class = "rlang_error"
  )
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "cannot summarise these variables together")
  expect_match(msg, "`b_1` (factor) and `c_1` (numeric)", fixed = TRUE)
  expect_match(msg, "need separate `makeme()` calls", fixed = TRUE)
})
