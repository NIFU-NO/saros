# Regression guard for #680. With showNA = "ifany", the default, or
# "always", crosstable() made a missing answer the level "NA" at the end of
# the levels, and then took the mean and median of the level codes, so each
# missing answer counted as the highest category plus one. The mean and
# median are now of the valid answers, whatever showNA says.

lv <- c("Low", "Some", "High")

# 3 Low, 4 Some, 20 High, and 13 missing; the groups alternate
na_data <- function() {
  d <- data.frame(
    q1 = factor(c(rep(lv, c(3, 4, 20)), rep(NA, 13)), lv, ordered = TRUE),
    g = factor(rep(c("a", "b"), 20))
  )
  attr(d$q1, "label") <- "Q1"
  attr(d$g, "label") <- "Group"
  d
}

valid_mean <- function(x) mean(as.integer(x), na.rm = TRUE)
valid_median <- function(x) stats::median(as.integer(x), na.rm = TRUE)

testthat::test_that("the mean and median leave the missing answers out, whatever showNA says", {
  d <- na_data()
  # Positive control: counting the missing answers as 4 gives another mean
  testthat::expect_false(isTRUE(all.equal(
    valid_mean(d$q1),
    mean(c(as.integer(d$q1[!is.na(d$q1)]), rep(4, 13)))
  )))

  for (show_na in c("ifany", "always", "never")) {
    x <- makeme(data = d, dep = q1, showNA = show_na)$data
    testthat::expect_equal(unique(x$.mean), valid_mean(d$q1), info = show_na)
    testthat::expect_equal(unique(x$.median), valid_median(d$q1), info = show_na)
  }
})

testthat::test_that("the missing answers are still shown and counted as before", {
  x <- makeme(data = na_data(), dep = q1)$data
  # The plot data have the missing answers as an NA category
  testthat::expect_identical(as.character(x$.category[1:3]), lv)
  testthat::expect_true(is.na(x$.category[4]))
  testthat::expect_identical(x$.count, c(3L, 4L, 20L, 13L))
  testthat::expect_equal(unique(x$.count_per_dep), 40)
  testthat::expect_equal(x$.proportion, c(3, 4, 20, 13) / 40)
})

testthat::test_that("the mean of each group leaves out its missing answers", {
  d <- na_data()
  x <- makeme(data = d, dep = q1, indep = g)$data
  means <- unique(x[, c("g", ".mean")])
  # The plot data name each group with its variable label: "a___Q1"
  groups <- sub("___.*$", "", as.character(means$g))
  expected <- tapply(as.integer(d$q1), d$g, mean, na.rm = TRUE)
  testthat::expect_equal(
    means$.mean[match(names(expected), groups)],
    unname(as.numeric(expected))
  )
})

testthat::test_that("sorting by the mean follows the valid answers", {
  d <- na_data()
  # q2: mostly Low, so a lower valid mean than q1; with its missing answers
  # counted as 4 it came out at 2.225 against 3.075 for q1
  d$q2 <- factor(c(rep(lv, c(20, 4, 3)), rep(NA, 13)), lv, ordered = TRUE)
  attr(d$q2, "label") <- "Q2"
  x <- makeme(data = d, dep = c(q1, q2), sort_dep_by = ".mean")$data
  means <- unique(x[, c(".variable_name", ".mean")])
  testthat::expect_equal(
    means$.mean[match(c("q1", "q2"), means$.variable_name)],
    c(valid_mean(d$q1), valid_mean(d$q2))
  )
})

testthat::test_that("the mean data label shows the mean of the valid answers", {
  tbl <- makeme(
    data = na_data(),
    dep = q1,
    type = "cat_table_html",
    data_label = "mean",
    digits = 2
  )
  testthat::expect_identical(tbl[["Low"]], format(round(valid_mean(na_data()$q1), 2), nsmall = 2))
})

testthat::test_that("a survey object leaves the missing answers out too", {
  testthat::skip_if_not_installed("srvyr")
  d <- na_data()
  d$w <- 1
  svy <- srvyr::as_survey_design(d, ids = 1, weights = w)
  for (show_na in c("ifany", "never")) {
    x <- saros:::crosstable(svy, dep = "q1", showNA = show_na)
    testthat::expect_equal(unique(x$.mean), valid_mean(d$q1), info = show_na)
  }
})
