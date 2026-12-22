# sigtest_table_html stopped for a numeric dep by a numeric indep, and gave
# a categorical dep by a numeric indep a row for each value of the indep,
# grouping the descriptives by it (#718). The p-values are shown with three
# decimals.

test_that("a numeric dep by a numeric indep gets Spearman's test in one row", {
  out <- makeme(ex_survey, dep = c_1, indep = c_2, type = "sigtest_table_html")
  expect_equal(nrow(out), 1)
  expect_equal(out$.bi_test, "Spearman Rank Correlation")
  expect_equal(
    as.numeric(out$.p_value),
    round(
      stats::cor.test(
        ex_survey$c_1,
        ex_survey$c_2,
        method = "spearman",
        exact = FALSE
      )$p.value,
      3
    )
  )
  # The respondents who answered both, and the dep's columns without indep
  ok <- !is.na(ex_survey$c_1) & !is.na(ex_survey$c_2)
  expect_equal(out$n_pairs, sum(ok))
  expect_equal(out$mean, mean(ex_survey$c_1, na.rm = TRUE))
  expect_equal(out$n_valid, sum(!is.na(ex_survey$c_1)))
  expect_false(any(grepl("_[0-9]", names(out))))
})

test_that("a categorical dep by a numeric indep gets one row (#718)", {
  out <- makeme(ex_survey, dep = b_1, indep = c_2, type = "sigtest_table_html")
  expect_equal(nrow(out), 1)
  expect_equal(out$.bi_test, "ANOVA (indep by dep)")
  expect_equal(
    as.numeric(out$.p_value),
    round(summary(stats::aov(c_2 ~ b_1, data = ex_survey))[[1]]$`Pr(>F)`[1], 3)
  )
  expect_equal(out$n_pairs, sum(!is.na(ex_survey$b_1) & !is.na(ex_survey$c_2)))
  expect_equal(out$n_valid, sum(!is.na(ex_survey$b_1)))
  expect_false("c_2" %in% names(out))
})

test_that("a categorical indep keeps its groups and gets no n_pairs (#718)", {
  out <- makeme(ex_survey, dep = c_1, indep = x1_sex, type = "sigtest_table_html")
  expect_equal(nrow(out), 1)
  expect_true(all(c("mean_Males", "mean_Females") %in% names(out)))
  expect_false("n_pairs" %in% names(out))
})

test_that("a numeric and a categorical indep give a row each (#718)", {
  out <- makeme(
    ex_survey,
    dep = c_1,
    indep = c(x1_sex, c_2),
    type = "sigtest_table_html"
  )
  expect_equal(out$.bi_test, c("ANOVA", "Spearman Rank Correlation"))
  expect_equal(is.na(out$n_pairs), c(TRUE, FALSE))
})

test_that("ordered and integer variables get a p-value (#718)", {
  d <- ex_survey
  d$b_1_ord <- factor(d$b_1, ordered = TRUE)
  d$c_1_int <- as.integer(round(d$c_1))
  d$c_2_int <- as.integer(round(d$c_2))
  calls <- list(
    list(dep = "b_1_ord", indep = "c_2", test = "Spearman Rank Correlation"),
    list(dep = "c_1", indep = "b_1_ord", test = "Spearman Rank Correlation"),
    list(dep = "c_1_int", indep = "c_2_int", test = "Spearman Rank Correlation"),
    list(dep = "c_1_int", indep = "x1_sex", test = "ANOVA"),
    list(dep = "b_1_ord", indep = NULL, test = "Chi-squared Goodness-of-Fit Test")
  )
  for (x in calls) {
    out <- makeme(
      d,
      dep = tidyselect::all_of(x$dep),
      indep = tidyselect::all_of(x$indep),
      type = "sigtest_table_html"
    )
    info <- paste(x$dep, "by", x$indep %||% "nothing")
    expect_equal(nrow(out), 1, info = info)
    expect_equal(out$.bi_test, x$test, info = info)
    expect_false(is.na(out$.p_value), info = info)
  }
})

test_that("other types still stop for a numeric indep (#718)", {
  expect_error(
    makeme(ex_survey, dep = c_1, indep = c_2, type = "int_table_html"),
    "cannot yet show a numeric `dep` by a numeric `indep`"
  )
})
