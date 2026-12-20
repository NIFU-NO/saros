# Regression guard for #654. When the hide_for_crowd_if_* rules leave fewer
# than two crowds, makeme() returns a named list of one, or an empty data
# frame. That is the rules working, yet txt_from_cat_mesos_plots() warned
# that it needs two elements, and crowd_plots_as_tabset() that its input was
# empty. A report for many groups got these warnings for every chunk of every
# small group. Other input that the two cannot use still warns.

# 30 respondents in school A (the target) and 20 in school B
crowd_data <- function() {
  d <- data.frame(
    school = factor(rep(c("A", "B"), c(30, 20))),
    q1 = factor(
      rep(c("Low", "High", "High", "Low", "High"), 10),
      levels = c("Low", "High"),
      ordered = TRUE
    )
  )
  attr(d$q1, "label") <- "How satisfied are you?"
  d
}

two_crowds <- function(...) {
  makeme(
    data = crowd_data(),
    dep = q1,
    crowd = c("target", "others"),
    mesos_var = "school",
    mesos_group = "A",
    ...
  )
}

testthat::test_that("one crowd left: no sentence and no warning", {
  # The others (20) are under the threshold, the target (30) is not
  one <- two_crowds(hide_for_crowd_if_valid_n_below = 25)
  testthat::expect_named(one, "Target")

  testthat::expect_no_warning(txt <- txt_from_cat_mesos_plots(one))
  testthat::expect_identical(txt, character())
  testthat::expect_identical(
    txt_from_cat_mesos_plots(one, fallback_string = "No comparison."),
    "No comparison."
  )
})

testthat::test_that("no crowd left: no sentence, no tabset and no warning", {
  none <- two_crowds(hide_for_crowd_if_valid_n_below = 35)
  testthat::expect_identical(dim(none), c(0L, 0L))

  testthat::expect_no_warning(txt <- txt_from_cat_mesos_plots(none))
  testthat::expect_identical(txt, character())

  testthat::expect_no_warning(
    output <- utils::capture.output(result <- crowd_plots_as_tabset(none))
  )
  testthat::expect_identical(output, character())
  testthat::expect_null(result)
})

testthat::test_that("two crowds are still compared, without a warning", {
  # Both groups answer "High" at the same rate, so there is no sentence to
  # write; what matters is that the comparison runs and says nothing
  both <- two_crowds()
  testthat::expect_named(both, c("Target", "Others"))
  testthat::expect_no_warning(
    txt <- txt_from_cat_mesos_plots(both, min_prop_diff = 0)
  )
  testthat::expect_type(txt, "character")
})

testthat::test_that("input that is not a makeme() result still warns", {
  plot <- makeme(data = crowd_data(), dep = q1)

  # A single plot, as makeme() returns it for one crowd
  testthat::expect_warning(
    txt_from_cat_mesos_plots(plot),
    "must be a list"
  )
  # A list of one without a name
  testthat::expect_warning(
    txt_from_cat_mesos_plots(list(plot)),
    "at least 2 elements"
  )
  # An empty list
  testthat::expect_warning(
    txt_from_cat_mesos_plots(list()),
    "at least 2 elements"
  )
  # And for crowd_plots_as_tabset(), an empty list
  testthat::expect_warning(crowd_plots_as_tabset(list()), "empty")
})

testthat::test_that("the warnings name fallback_string instead of printing it", {
  plot <- makeme(data = crowd_data(), dep = q1)
  # The default fallback_string is character(), which printed as nothing:
  # "Returning ."
  cnd <- rlang::catch_cnd(txt_from_cat_mesos_plots(list(plot)), classes = "warning")
  msg <- cli::ansi_strip(conditionMessage(cnd))
  testthat::expect_match(msg, "Returning `fallback_string`.", fixed = TRUE)
  testthat::expect_no_match(msg, "Returning .", fixed = TRUE)
})
