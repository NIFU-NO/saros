# makeme() drops a crowd that has nothing left to show. A call for several
# crowds used to return the one crowd that was left on its own, so the shape
# of the result depended on the data, and code written for a list of crowds
# failed for some groups only (#645).

# 30 respondents in school A (the target) and 20 in school B (the others).
# A threshold of 25 hides the others and keeps the target. A threshold of 35
# hides the target, and with it the others (#622), but not everyone.
single_crowd_data <- function() {
  d <- data.frame(
    school = factor(rep(c("A", "B"), c(30, 20))),
    q1 = factor(
      rep(c("Low", "High", "High", "Low", "High"), 10),
      levels = c("Low", "High"),
      ordered = TRUE
    ),
    age = rep(c(20, 30, 40, 50, 60), 10)
  )
  attr(d$q1, "label") <- "How satisfied are you?"
  attr(d$age, "label") <- "Age"
  d
}

single_crowd_makeme <- function(..., crowd = c("target", "others")) {
  saros::makeme(
    data = single_crowd_data(),
    crowd = crowd,
    mesos_var = "school",
    mesos_group = "A",
    ...
  )
}

n_matches <- function(pattern, x) {
  sum(grepl(pattern, x))
}

test_that("a call for several crowds returns a list when one crowd is left", {
  plots <- single_crowd_makeme(dep = q1, hide_for_crowd_if_valid_n_below = 25)
  expect_false(ggplot2::is_ggplot(plots))
  expect_named(plots, "Target")
  expect_true(ggplot2::is_ggplot(plots$Target))

  tbls <- single_crowd_makeme(
    dep = q1,
    type = "cat_table_html",
    hide_for_crowd_if_valid_n_below = 25
  )
  expect_false(is.data.frame(tbls))
  expect_named(tbls, "Target")
  expect_s3_class(tbls$Target, "data.frame")
  expect_identical(tbls$Target[["Total (N)"]], 30L)

  int_plots <- single_crowd_makeme(
    dep = age,
    type = "int_plot_html",
    hide_for_crowd_if_valid_n_below = 25
  )
  expect_named(int_plots, "Target")
  expect_true(ggplot2::is_ggplot(int_plots$Target))
})

test_that("the crowd that is left can be any of those asked for", {
  # The target is hidden, everyone is not
  tbls <- single_crowd_makeme(
    dep = q1,
    type = "cat_table_html",
    crowd = c("target", "all"),
    hide_for_crowd_if_valid_n_below = 35
  )
  expect_named(tbls, "All")
  expect_identical(tbls$All[["Total (N)"]], 50L)

  # The order in `crowd` makes no difference
  tbls <- single_crowd_makeme(
    dep = q1,
    type = "cat_table_html",
    crowd = c("others", "target"),
    hide_for_crowd_if_valid_n_below = 25
  )
  expect_named(tbls, "Target")
})

test_that("the crowd that is left keeps the name from translations", {
  tbls <- single_crowd_makeme(
    dep = q1,
    type = "cat_table_html",
    hide_for_crowd_if_valid_n_below = 25,
    translations = list(crowd_target = "School A")
  )
  expect_named(tbls, "School A")
})

test_that("the result has the same shape with and without simplify_output", {
  for (simplify_output in c(TRUE, FALSE)) {
    tbls <- single_crowd_makeme(
      dep = q1,
      type = "cat_table_html",
      hide_for_crowd_if_valid_n_below = 25,
      simplify_output = simplify_output
    )
    expect_named(tbls, "Target")
    expect_s3_class(tbls$Target, "data.frame")
  }
})

test_that("a call for a single crowd still returns the output itself", {
  # The default crowd
  plot <- saros::makeme(data = single_crowd_data(), dep = q1)
  expect_true(ggplot2::is_ggplot(plot))

  plot <- single_crowd_makeme(dep = q1, crowd = "target")
  expect_true(ggplot2::is_ggplot(plot))

  tbl <- single_crowd_makeme(
    dep = q1,
    type = "cat_table_html",
    crowd = "target"
  )
  expect_s3_class(tbl, "data.frame")
  expect_identical(tbl[["Total (N)"]], 30L)

  # ... unless it is told not to
  tbls <- single_crowd_makeme(
    dep = q1,
    type = "cat_table_html",
    crowd = "target",
    simplify_output = FALSE
  )
  expect_false(is.data.frame(tbls))
  expect_named(tbls, "Target")
})

test_that("the other shapes of a call for several crowds are unchanged", {
  # Both crowds have something to show
  tbls <- single_crowd_makeme(dep = q1, type = "cat_table_html")
  expect_named(tbls, c("Target", "Others"))

  # No crowd has: an empty data frame, with and without simplify_output
  for (simplify_output in c(TRUE, FALSE)) {
    none <- single_crowd_makeme(
      dep = q1,
      type = "cat_table_html",
      hide_for_crowd_if_valid_n_below = 35,
      simplify_output = simplify_output
    )
    expect_s3_class(none, "data.frame")
    expect_identical(dim(none), c(0L, 0L))
  }
})

test_that("process_output_results() simplifies for a single crowd only", {
  one <- list(target = data.frame(x = 1))
  args_for <- function(crowd, simplify_output = TRUE) {
    list(
      translations = list(),
      simplify_output = simplify_output,
      crowd = crowd
    )
  }

  expect_s3_class(process_output_results(one, args_for("target")), "data.frame")

  kept <- process_output_results(one, args_for(c("target", "others")))
  expect_false(is.data.frame(kept))
  expect_named(kept, "target")

  # The same crowd named twice is one crowd
  expect_s3_class(
    process_output_results(one, args_for(c("target", "target"))),
    "data.frame"
  )

  kept <- process_output_results(one, args_for("target", simplify_output = FALSE))
  expect_named(kept, "target")
})

test_that("the tabset helpers take the result when one crowd is left", {
  skip_if_not_installed("knitr")
  withr::local_dir(withr::local_tempdir())

  # crowd_plots_as_tabset() stopped here: `plot_list` must be a list
  plots <- single_crowd_makeme(dep = q1, hide_for_crowd_if_valid_n_below = 25)
  expect_no_error(
    output <- capture.output(saros::crowd_plots_as_tabset(plots, save = FALSE))
  )
  expect_identical(grep("^#####", output, value = TRUE), "##### Target")
  # The caption of the target: 30 respondents
  expect_identical(n_matches("N = 30", output), 1L)

  # crowd_tables_as_tabset() wrote one tab per column here
  tbls <- single_crowd_makeme(
    dep = q1,
    type = "cat_table_html",
    hide_for_crowd_if_valid_n_below = 25
  )
  output <- capture.output(saros::crowd_tables_as_tabset(tbls))
  expect_identical(grep("^#####", output, value = TRUE), "##### Target")
})

test_that("a loop over the names of the result meets crowds, not columns", {
  # The loop that chunks drafted by saros.base run over a list of crowds
  tbls <- single_crowd_makeme(
    dep = q1,
    type = "cat_table_html",
    hide_for_crowd_if_valid_n_below = 25
  )
  seen <- vapply(names(tbls), function(.x) class(tbls[[.x]])[1], character(1))
  expect_named(seen, "Target")
  expect_true(all(vapply(names(tbls), function(.x) is.data.frame(tbls[[.x]]), logical(1))))
})

test_that("txt_from_cat_mesos_plots() has nothing to compare with one crowd", {
  plots <- single_crowd_makeme(dep = q1, hide_for_crowd_if_valid_n_below = 25)
  # Without a warning since #654: the hiding rules working
  expect_no_warning(txt <- saros::txt_from_cat_mesos_plots(plots))
  expect_identical(txt, character())
})
