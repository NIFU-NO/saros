# The hide_for_crowd_if_* thresholds can differ between questions: whole
# numbers named by variable, with at most one unnamed value for the others
# (#662). A follow-up question that only some respondents get often needs
# another threshold than the rest of its battery, and a vector was refused.

lv <- c("Low", "Some", "High")

# q1: 8 valid answers, q2: 15, q3: 30, all three categories used
threshold_data <- function() {
  n <- 30
  d <- data.frame(
    q1 = factor(c(rep(lv, length.out = 8), rep(NA, n - 8)), lv),
    q2 = factor(c(rep(lv, length.out = 15), rep(NA, n - 15)), lv),
    q3 = factor(rep(lv, length.out = n), lv),
    g = factor(rep(c("a", "b"), length.out = n))
  )
  for (v in c("q1", "q2", "q3")) attr(d[[v]], "label") <- toupper(v)
  d
}

shown <- function(...) {
  out <- makeme(data = threshold_data(), dep = q1:q3, ...)
  sort(unique(as.character(out$data$.variable_name)))
}

testthat::test_that("two questions in one figure can have different thresholds", {
  # A single threshold for all three
  testthat::expect_equal(
    shown(hide_for_crowd_if_valid_n_below = 10),
    c("q2", "q3")
  )
  # q1 gets 5 and q2 20; q3 gets the unnamed 10
  testthat::expect_equal(
    shown(hide_for_crowd_if_valid_n_below = c(q1 = 5, q2 = 20, 10)),
    c("q1", "q3")
  )
  # The unnamed value can come first
  testthat::expect_equal(
    shown(hide_for_crowd_if_valid_n_below = c(10, q1 = 5)),
    c("q1", "q2", "q3")
  )
})

testthat::test_that("without an unnamed value, the others get the default", {
  testthat::expect_equal(
    shown(hide_for_crowd_if_valid_n_below = c(q2 = 20)),
    c("q1", "q3")
  )
  # The default of hide_for_crowd_if_category_k_below is 2: q3 uses one
  # category and is hidden by it, while q1 is allowed one
  d <- threshold_data()
  d$q1 <- factor(ifelse(is.na(d$q1), NA, "High"), lv)
  d$q3 <- factor(rep("Low", nrow(d)), lv)
  out <- makeme(d, dep = q1:q3, hide_for_crowd_if_category_k_below = c(q1 = 1))
  testthat::expect_equal(
    sort(unique(as.character(out$data$.variable_name))),
    c("q1", "q2")
  )
})

testthat::test_that("the cell and category thresholds can be named too", {
  # q1 has 8 answers over two groups: its smallest cell has 1 or 2
  testthat::expect_equal(
    shown(indep = g, hide_for_crowd_if_cell_n_below = c(q2 = 1, q3 = 1, 3)),
    c("q2", "q3")
  )
  # q1's smallest category has 2 answers, q2's 5
  testthat::expect_equal(
    shown(hide_for_crowd_if_category_n_below = c(q1 = 2, 5)),
    c("q1", "q2", "q3")
  )
  testthat::expect_equal(
    shown(hide_for_crowd_if_category_n_below = c(q1 = 3, 5)),
    c("q2", "q3")
  )
})

testthat::test_that("a name that is not a column is an error", {
  testthat::expect_error(
    shown(hide_for_crowd_if_valid_n_below = c(q9 = 5, 10)),
    "q9"
  )
  # A column that is not among dep is ignored
  testthat::expect_equal(
    shown(hide_for_crowd_if_valid_n_below = c(g = 50, 10)),
    c("q2", "q3")
  )
})

testthat::test_that("a threshold must be whole numbers with one unnamed at most", {
  testthat::expect_error(
    shown(hide_for_crowd_if_valid_n_below = c(5, 10)),
    "at most one unnamed"
  )
  testthat::expect_error(
    shown(hide_for_crowd_if_valid_n_below = c(q1 = 5, q1 = 6)),
    "hide_for_crowd_if_valid_n_below"
  )
  testthat::expect_error(
    shown(hide_for_crowd_if_valid_n_below = c(q1 = 5.5)),
    "whole number"
  )
  testthat::expect_error(
    shown(hide_for_crowd_if_valid_n_below = c(q1 = NA, 5)),
    "whole number"
  )
})

testthat::test_that("named thresholds work with global_settings_set()", {
  withr::defer(saros::global_settings_reset(fn_name = "makeme", quiet = TRUE))
  saros::global_settings_set(
    new = list(hide_for_crowd_if_valid_n_below = c(q2 = 20, q7 = 3, 10)),
    fn_name = "makeme",
    quiet = TRUE
  )
  # q7 is not in this data: the error says it may come from the setting
  testthat::expect_error(shown(), "global_settings_set")

  saros::global_settings_set(
    new = list(hide_for_crowd_if_valid_n_below = c(q2 = 20, g = 3, 10)),
    fn_name = "makeme",
    quiet = TRUE
  )
  testthat::expect_equal(shown(), "q3")
})

testthat::test_that("named thresholds apply for each crowd", {
  # In group a, q1 has 4 valid answers, q2 8 and q3 15
  out <- makeme(
    threshold_data(),
    dep = q1:q3,
    crowd = c("target", "all"),
    mesos_var = "g",
    mesos_group = "a",
    hide_for_crowd_if_valid_n_below = c(q1 = 5, q2 = 10, 0),
    simplify_output = FALSE
  )
  vars <- lapply(out, function(p) {
    sort(unique(as.character(p$data$.variable_name)))
  })
  testthat::expect_equal(vars[[1]], "q3")
  testthat::expect_equal(vars[[2]], c("q1", "q2", "q3"))
})
