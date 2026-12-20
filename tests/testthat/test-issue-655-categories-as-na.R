# Regression guard for #655. categories_treated_as_na, such as "Don't know"
# and "Not relevant", only changed sorting and colours. The categories still
# counted as valid answers in the mean, the median, the N, the proportions
# and the hide_for_crowd_if_* rules. They are now treated exactly as NA: left
# out of the mean, the median and the rules, and shown, or dropped, as NA is
# under showNA.

lv <- c("Low", "Some", "High", "Don't know", "Not relevant")
na_cats <- c("Don't know", "Not relevant")

# 3 Low, 4 Some, 20 High, 8 Don't know and 5 Not relevant
cats_data <- function() {
  d <- data.frame(q1 = factor(rep(lv, c(3, 4, 20, 8, 5)), lv, ordered = TRUE))
  attr(d$q1, "label") <- "Q1"
  d
}

# The same answers with the two categories set to NA beforehand
na_data <- function() {
  d <- cats_data()
  d$q1[d$q1 %in% na_cats] <- NA
  d$q1 <- droplevels(d$q1)
  d
}

summary_of <- function(data, ...) {
  makeme(data = data, dep = q1, ...)$data
}

valid_mean <- mean(c(rep(1, 3), rep(2, 4), rep(3, 20)))

testthat::test_that("the mean and median are those of the valid answers", {
  # Positive control: with the two categories counted as 4 and 5, the mean
  # is another
  testthat::expect_equal(unique(summary_of(cats_data())$.mean), 3.2)

  for (show_na in c("ifany", "always", "never")) {
    x <- summary_of(cats_data(), showNA = show_na, categories_treated_as_na = na_cats)
    testthat::expect_equal(unique(x$.mean), valid_mean, info = show_na)
    testthat::expect_equal(unique(x$.median), 3, info = show_na)
  }
})

testthat::test_that("the N and proportions are those of NA set beforehand", {
  for (show_na in c("ifany", "never")) {
    x <- summary_of(cats_data(), showNA = show_na, categories_treated_as_na = na_cats)
    y <- summary_of(na_data(), showNA = show_na)
    testthat::expect_equal(unique(x$.count_per_dep), unique(y$.count_per_dep), info = show_na)
    testthat::expect_equal(sum(x$.proportion), 1, info = show_na)
    testthat::expect_equal(
      x$.proportion[as.character(x$.category) %in% c("Low", "Some", "High")],
      y$.proportion[as.character(y$.category) %in% c("Low", "Some", "High")],
      info = show_na
    )
  }
  # Shown, N counts them, as it counts NA when NA is shown
  x <- summary_of(cats_data(), categories_treated_as_na = na_cats)
  testthat::expect_equal(unique(x$.count_per_dep), 40)
  # Dropped with showNA = "never": N is the valid N
  x <- summary_of(cats_data(), showNA = "never", categories_treated_as_na = na_cats)
  testthat::expect_equal(unique(x$.count_per_dep), 27)
})

testthat::test_that("the categories are shown under their own labels, or dropped, as NA is", {
  x <- summary_of(cats_data(), categories_treated_as_na = na_cats)
  testthat::expect_identical(as.character(x$.category), lv)

  x <- summary_of(cats_data(), showNA = "never", categories_treated_as_na = na_cats)
  testthat::expect_identical(as.character(x$.category), c("Low", "Some", "High"))
  # Also from the levels, so a legend has no entry for them
  testthat::expect_false(any(na_cats %in% levels(x$.category)))
})

testthat::test_that("the hide rules count valid answers only", {
  # 3 valid answers and 5 Don't know: hidden by a threshold of 5 now
  d <- data.frame(q1 = factor(
    rep(c("Low", "High", "Don't know"), c(1, 2, 5)),
    c("Low", "High", "Don't know")
  ))
  attr(d$q1, "label") <- "Q1"
  table_of <- function(...) {
    makeme(data = d, dep = q1, type = "cat_table_html", ...)
  }
  # Positive control: without the argument the threshold is passed
  testthat::expect_equal(nrow(table_of(hide_for_crowd_if_valid_n_below = 5)), 1)
  hidden <- table_of(
    hide_for_crowd_if_valid_n_below = 5,
    categories_treated_as_na = "Don't know"
  )
  testthat::expect_identical(dim(hidden), c(0L, 0L))

  # The smallest category: 1 Low; 5 Don't know does not lift it
  testthat::expect_equal(nrow(table_of(hide_for_crowd_if_category_n_below = 2)), 0)
  testthat::expect_equal(
    nrow(table_of(
      hide_for_crowd_if_category_n_below = 2,
      categories_treated_as_na = "Don't know"
    )),
    0
  )
})

testthat::test_that("a category treated as NA is not a category used", {
  # Only High and Don't know: one category used, under the default
  # hide_for_crowd_if_category_k_below = 2
  d <- data.frame(q1 = factor(rep(c("High", "Don't know"), c(10, 5)), c("Low", "High", "Don't know")))
  attr(d$q1, "label") <- "Q1"
  shown <- makeme(data = d, dep = q1, type = "cat_table_html")
  testthat::expect_equal(nrow(shown), 1)
  hidden <- makeme(data = d, dep = q1, type = "cat_table_html", categories_treated_as_na = "Don't know")
  testthat::expect_identical(dim(hidden), c(0L, 0L))
})

testthat::test_that("a variable whose answers are all such categories is hidden, as an all-NA one is", {
  d <- cats_data()
  d$q2 <- factor(rep(c("Don't know", "Not relevant"), 20), lv, ordered = TRUE)
  attr(d$q2, "label") <- "Q2"
  x <- makeme(data = d, dep = c(q1, q2), categories_treated_as_na = na_cats)$data
  testthat::expect_identical(unique(x$.variable_name), "q1")
})

testthat::test_that("a small category or cell of such answers no longer hides the variable", {
  # Leaving the categories out can only remove categories and cells, so these
  # two rules can only hide less: one Don't know hid the whole variable
  # Every valid cell of q1 by g holds 2 answers, the one Don't know cell 1
  d <- data.frame(
    q1 = factor(
      c(rep("Low", 4), rep("High", 4), "Don't know"),
      c("Low", "High", "Don't know")
    ),
    g = factor(c("a", "a", "b", "b", "a", "a", "b", "b", "a"))
  )
  testthat::expect_identical(
    as.integer(table(d$q1, d$g)),
    c(2L, 2L, 1L, 2L, 2L, 0L)
  )
  attr(d$q1, "label") <- "Q1"
  attr(d$g, "label") <- "G"
  table_of <- function(...) {
    makeme(data = d, dep = q1, type = "cat_table_html", ...)
  }
  testthat::expect_equal(nrow(table_of(hide_for_crowd_if_category_n_below = 2)), 0)
  testthat::expect_equal(
    nrow(table_of(hide_for_crowd_if_category_n_below = 2, categories_treated_as_na = "Don't know")),
    1
  )
  # With g: cells of at least 2, but the Don't know cell holds 1
  testthat::expect_equal(nrow(table_of(indep = g, hide_for_crowd_if_cell_n_below = 2)), 0)
  testthat::expect_gt(
    nrow(table_of(indep = g, hide_for_crowd_if_cell_n_below = 2, categories_treated_as_na = "Don't know")),
    0
  )
})

testthat::test_that("without the argument nothing changes", {
  # Compared on the data: a plot carries the environment of its call
  testthat::expect_identical(
    makeme(data = cats_data(), dep = q1)$data,
    makeme(data = cats_data(), dep = q1, categories_treated_as_na = NULL)$data
  )
  testthat::expect_identical(
    makeme(data = cats_data(), dep = q1, categories_treated_as_na = "Not a category")$data,
    makeme(data = cats_data(), dep = q1)$data
  )
})

testthat::test_that("a survey object treats the categories as NA too", {
  testthat::skip_if_not_installed("srvyr")
  d <- cats_data()
  d$w <- 1
  svy <- srvyr::as_survey_design(d, ids = 1, weights = w)
  x <- saros:::crosstable(svy, dep = "q1", categories_treated_as_na = na_cats)
  testthat::expect_equal(unique(x$.mean), valid_mean)
  x <- saros:::crosstable(svy, dep = "q1", showNA = "never", categories_treated_as_na = na_cats)
  testthat::expect_identical(as.character(x$.category), c("Low", "Some", "High"))
  testthat::expect_equal(unique(x$.mean), valid_mean)
})
