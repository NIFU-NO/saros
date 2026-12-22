# sigtest_table_html stopped when a numeric or ordered dep had a missing
# answer, unless showNA = "never": simple_descriptives() got
# na.rm = FALSE, so its statistics did not skip missing answers and IQR()
# refused them (#734). showNA decides whether the group of a missing indep
# is shown; the statistics always skip missing answers.

data_734 <- function() {
  d <- ex_survey
  d$c_1[1:3] <- NA
  d
}

sigtest_734 <- function(data, dep, ...) {
  makeme(
    data = data,
    dep = {{ dep }},
    indep = x1_sex,
    type = "sigtest_table_html",
    ...
  )
}

test_that("sigtest_table_html takes a numeric dep with a missing answer (#734)", {
  d <- data_734()
  for (show_na in c("ifany", "always", "never")) {
    out <- expect_no_error(sigtest_734(d, c_1:c_2, showNA = show_na))
    expect_equal(nrow(out), 2L)
  }
})

test_that("the statistics of sigtest_table_html skip missing answers (#734)", {
  d <- data_734()
  out <- sigtest_734(d, c_1)
  expect_equal(
    c(out$mean_Males, out$mean_Females),
    as.vector(tapply(d$c_1, d$x1_sex, mean, na.rm = TRUE)[c("Males", "Females")])
  )
  expect_equal(
    c(out$iqr_Males, out$iqr_Females),
    as.vector(tapply(d$c_1, d$x1_sex, stats::IQR, na.rm = TRUE)[c("Males", "Females")])
  )
  # The missing answers are still counted
  expect_equal(
    out$n_miss_Males + out$n_miss_Females,
    sum(is.na(d$c_1))
  )
})

test_that("showNA still decides whether the group of a missing indep is shown (#734)", {
  d <- data_734()
  d$x1_sex[4:6] <- NA
  for (show_na in c("ifany", "always", "never")) {
    out <- sigtest_734(d, c_1, showNA = show_na)
    expect_equal("mean_NA" %in% names(out), show_na != "never", info = show_na)
  }
})

test_that("sigtest_table_html takes an ordered dep with a missing answer (#734)", {
  d <- ex_survey
  d$b_ord <- factor(d$b_1, ordered = TRUE)
  attr(d$b_ord, "label") <- attr(d$b_1, "label")
  d$b_ord[1:3] <- NA
  out <- expect_no_error(sigtest_734(d, b_ord))
  expect_equal(nrow(out), 1L)
})

test_that("min and max are NA for a group whose answers are all missing (#734)", {
  d <- ex_survey
  d$c_1[d$x1_sex == "Males"] <- NA

  out <- expect_no_warning(sigtest_734(d, c_1))
  expect_true(is.na(out$min_Males))
  expect_true(is.na(out$max_Males))
  expect_false(is.na(out$min_Females))

  tbl <- expect_no_warning(
    makeme(d, dep = c_1:c_2, indep = x1_sex, type = "int_table_html")
  )
  expect_equal(sum(is.na(tbl$Min)), 1L)
  expect_equal(sum(is.na(tbl$Max)), 1L)
  expect_false(any(is.infinite(c(tbl$Min, tbl$Max))))

  expect_no_warning(
    makeme(d, dep = c_1:c_2, indep = x1_sex, type = "int_plot_html")
  )
})
