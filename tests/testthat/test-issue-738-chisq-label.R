# sigtest_table_html named the test of two categorical variables a
# goodness-of-fit test. It is Pearson's chi-squared test of independence on
# their cross-table. The test of one categorical variable against equal
# proportions is a goodness-of-fit test, and keeps its name (#738).

test_that("sigtest_table_html names the chi-squared test of two variables (#738)", {
  out <- makeme(
    ex_survey,
    dep = b_1:b_2,
    indep = x1_sex,
    type = "sigtest_table_html"
  )
  expect_equal(unique(out$.bi_test), "Chi-squared Test of Independence")
  # The same test: its p-value, which the table rounds and formats
  expect_equal(
    as.numeric(out$.p_value[out$`Var 1` == "b_1"]),
    suppressWarnings(
      stats::chisq.test(table(ex_survey$b_1, ex_survey$x1_sex))$p.value
    ),
    tolerance = 1e-3
  )
})

test_that("the test of one categorical variable is still a goodness-of-fit test (#738)", {
  out <- makeme(ex_survey, dep = b_1:b_2, type = "sigtest_table_html")
  expect_equal(unique(out$.bi_test), "Chi-squared Goodness-of-Fit Test")
})
