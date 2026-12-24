# makeme(dep_first_n = , dep_last_n = , sort_dep_reference = ,
# sort_dep_difference = ) (#661): the questions with the highest and the
# lowest results, and those furthest from a reference crowd.

# Ten answers per question, `yes` of them "Yes"
yes_no <- function(yes, n = 10) {
  factor(c(rep("Yes", yes), rep("No", n - yes)), levels = c("No", "Yes"))
}

with_labels <- function(data) {
  for (v in setdiff(names(data), "unit")) {
    attr(data[[v]], "label") <- paste0("Share - ", v)
  }
  data
}

# The shares of "Yes": q1 .9, q2 .5, q3 .7, q4 .2, q5 .7, q6 .1. Sorted from
# the largest, q3 comes before q5, its equal, as in `dep`.
six <- with_labels(data.frame(
  q1 = yes_no(9),
  q2 = yes_no(5),
  q3 = yes_no(7),
  q4 = yes_no(2),
  q5 = yes_no(7),
  q6 = yes_no(1)
))

# Two units of ten. The share of "Yes" in unit A, in unit B, and overall:
# q1 .9 .1 .5, q2 .2 .8 .5, q3 .6 .4 .5, q4 .5 .5 .5. Unit A minus all:
# q1 +.4, q2 -.3, q3 +.1, q4 0.
two_units <- with_labels(data.frame(
  unit = rep(c("A", "B"), each = 10),
  q1 = factor(c(yes_no(9), yes_no(1))),
  q2 = factor(c(yes_no(2), yes_no(8))),
  q3 = factor(c(yes_no(6), yes_no(4))),
  q4 = factor(c(yes_no(5), yes_no(5)))
))

questions <- function(x) {
  as.character(x[[".variable_label"]])
}

table_of <- function(
  data = six,
  dep = tidyselect::starts_with("q"),
  sort_dep_by = "Yes",
  ...
) {
  makeme(
    data = data,
    dep = {{ dep }},
    type = "cat_table_html",
    table_main_question_as_header = FALSE,
    sort_dep_by = sort_dep_by,
    ...
  )
}

unit_tables <- function(...) {
  table_of(
    data = two_units,
    mesos_var = "unit",
    mesos_group = "A",
    ...
  )
}

testthat::test_that("dep_first_n keeps the questions with the largest results, in order", {
  testthat::expect_equal(questions(table_of(dep_first_n = 2)), c("q1", "q3"))
  # Equal results keep their order in dep, so exactly n are kept
  testthat::expect_equal(
    questions(table_of(dep_first_n = 3)),
    c("q1", "q3", "q5")
  )
})

testthat::test_that("dep_last_n keeps the questions with the smallest results, in order", {
  testthat::expect_equal(questions(table_of(dep_last_n = 2)), c("q4", "q6"))
  testthat::expect_equal(
    questions(table_of(dep_first_n = 1, dep_last_n = 2)),
    c("q1", "q4", "q6")
  )
})

testthat::test_that("descend = FALSE turns the order around", {
  testthat::expect_equal(
    questions(table_of(dep_first_n = 2, descend = FALSE)),
    c("q6", "q4")
  )
})

testthat::test_that("the first and the last never overlap", {
  # Six questions: at most three each
  first <- questions(table_of(dep_first_n = 4))
  last <- questions(table_of(dep_last_n = 4))
  testthat::expect_equal(first, c("q1", "q3", "q5"))
  testthat::expect_equal(last, c("q2", "q4", "q6"))
  # Five: the first half rounded up, and the rest
  testthat::expect_equal(
    questions(table_of(dep = q1:q5, dep_first_n = 5)),
    c("q1", "q3", "q5")
  )
  testthat::expect_equal(
    questions(table_of(dep = q1:q5, dep_last_n = 5)),
    c("q2", "q4")
  )
})

testthat::test_that("cut_dep_lists() takes at most half for each list", {
  ranked <- c("a", "b", "c", "d", "e")
  testthat::expect_equal(saros:::cut_dep_lists(ranked, 2, 2), c("a", "b", "d", "e"))
  testthat::expect_equal(saros:::cut_dep_lists(ranked, 9, NULL), c("a", "b", "c"))
  testthat::expect_equal(saros:::cut_dep_lists(ranked, NULL, 9), c("d", "e"))
  testthat::expect_equal(saros:::cut_dep_lists(ranked), ranked)
  testthat::expect_equal(saros:::cut_dep_lists(character(), 2, 2), character())
  testthat::expect_equal(saros:::cut_dep_lists("a", 1, 1), "a")
})

testthat::test_that("a figure puts the first question at the top", {
  plot <- makeme(
    data = six,
    dep = tidyselect::starts_with("q"),
    type = "cat_plot_html",
    sort_dep_by = "Yes",
    dep_first_n = 3
  )
  testthat::expect_equal(
    levels(plot$data$.variable_label),
    c("q1", "q3", "q5")
  )
  built <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]
  # From the bottom up
  testthat::expect_equal(built$y$get_labels(), c("q5", "q3", "q1"))
})

testthat::test_that("ordered factors are sorted too", {
  ordered_six <- six
  for (v in names(ordered_six)) {
    label <- attr(ordered_six[[v]], "label")
    ordered_six[[v]] <- factor(
      ordered_six[[v]],
      levels = c("No", "Yes"),
      ordered = TRUE
    )
    attr(ordered_six[[v]], "label") <- label
  }
  testthat::expect_equal(
    questions(table_of(data = ordered_six, dep_first_n = 2)),
    c("q1", "q3")
  )
})

testthat::test_that("a question hidden for the crowd is not among those to choose from", {
  hidden_q1 <- six
  hidden_q1$q1[1:5] <- NA
  testthat::expect_equal(
    questions(table_of(
      data = hidden_q1,
      dep_first_n = 2,
      hide_for_crowd_if_valid_n_below = c(q1 = 6)
    )),
    c("q3", "q5")
  )
})

testthat::test_that("sort_dep_reference sorts by the difference, signed or absolute", {
  signed <- unit_tables(crowd = "target", sort_dep_reference = "all")
  testthat::expect_equal(questions(signed), c("q1", "q3", "q4", "q2"))
  testthat::expect_equal(
    questions(unit_tables(
      crowd = "target",
      sort_dep_reference = "all",
      dep_first_n = 1,
      dep_last_n = 1
    )),
    c("q1", "q2")
  )
  absolute <- unit_tables(
    crowd = "target",
    sort_dep_reference = "all",
    sort_dep_difference = "absolute",
    dep_first_n = 2
  )
  testthat::expect_equal(questions(absolute), c("q1", "q2"))
})

testthat::test_that("a question hidden for the reference is left out", {
  # Unit B, the others, has no answers to q3
  no_q3 <- two_units
  no_q3$q3[no_q3$unit == "B"] <- NA
  out <- table_of(
    data = no_q3,
    mesos_var = "unit",
    mesos_group = "A",
    crowd = "target",
    sort_dep_reference = "others"
  )
  testthat::expect_equal(questions(out), c("q1", "q4", "q2"))
})

testthat::test_that("every crowd shows the questions the first crowd chose, in its order", {
  out <- unit_tables(
    crowd = c("target", "others", "all"),
    dep_first_n = 2,
    simplify_output = FALSE
  )
  # Unit A's two largest; the others alone would have chosen q2 and q3
  for (crowd in names(out)) {
    testthat::expect_equal(questions(out[[crowd]]), c("q1", "q3"))
  }
})

testthat::test_that("the first crowd chooses also when the crowds are reordered", {
  # hide_for_all_crowds_if_hidden_for_crowd puts "all" first internally.
  # Overall every share is .5, so "all" would have chosen q1 and q2.
  out <- unit_tables(
    crowd = c("target", "all"),
    hide_for_all_crowds_if_hidden_for_crowd = "all",
    dep_first_n = 2
  )
  for (crowd in names(out)) {
    testthat::expect_equal(questions(out[[crowd]]), c("q1", "q3"))
  }
})

testthat::test_that("the reference need not be among the crowds shown", {
  # Unit A minus unit B: q1 +.8, q2 -.6, q3 +.2, q4 0
  out <- unit_tables(
    crowd = "target",
    sort_dep_reference = "others",
    dep_first_n = 2,
    simplify_output = FALSE
  )
  testthat::expect_equal(names(out), "Target")
  testthat::expect_equal(questions(out[[1]]), c("q1", "q3"))
})

testthat::test_that("an independent variable is averaged over its groups", {
  with_sex <- six
  with_sex$sex <- factor(rep(c("F", "M"), 5))
  out <- makeme(
    data = with_sex,
    dep = tidyselect::starts_with("q"),
    indep = sex,
    type = "cat_table_html",
    table_main_question_as_header = FALSE,
    # The highest category, "Yes": one category with indep fails (#695)
    sort_dep_by = ".top",
    dep_first_n = 2
  )
  testthat::expect_setequal(unique(questions(out)), c("q1", "q3"))
})

testthat::test_that("record_hidden reports on the questions kept", {
  out <- table_of(dep_first_n = 2, record_hidden = TRUE)
  record <- attr(out, "saros_hidden")
  testthat::expect_equal(record$dep, c("q1", "q3"))
  testthat::expect_equal(record$hidden$all, character())
})

testthat::test_that("nothing to choose from gives an empty result", {
  out <- table_of(dep_first_n = 2, hide_for_crowd_if_valid_n_below = 11)
  testthat::expect_s3_class(out, "data.frame")
  testthat::expect_equal(nrow(out), 0)
})

testthat::test_that("survey data are chosen from, weighted", {
  testthat::skip_if_not_installed("srvyr")
  weighted <- six
  weighted$w <- 1
  design <- srvyr::as_survey_design(weighted, weights = w)
  testthat::expect_equal(
    questions(makeme(
      data = design,
      dep = tidyselect::starts_with("q"),
      type = "cat_table_html",
      table_main_question_as_header = FALSE,
      sort_dep_by = "Yes",
      dep_first_n = 2
    )),
    c("q1", "q3")
  )
})

testthat::test_that("the arguments are checked", {
  testthat::expect_error(
    makeme(
      data = ex_survey,
      dep = c_1:c_2,
      type = "int_plot_html",
      dep_first_n = 2
    ),
    "output types"
  )
  testthat::expect_error(
    table_of(sort_dep_reference = "all"),
    "crowd other than the reference"
  )
  testthat::expect_error(
    unit_tables(
      crowd = "target",
      sort_dep_reference = "all",
      sort_dep_by = ".variable_position"
    ),
    "compared on"
  )
  testthat::expect_error(
    table_of(dep_first_n = 2, sort_dep_by = ".sum_value"),
    "cannot choose the questions"
  )
  testthat::expect_error(table_of(dep_first_n = 0), "dep_first_n")
  testthat::expect_error(table_of(dep_last_n = 1.5), "dep_last_n")
  testthat::expect_error(
    table_of(sort_dep_difference = "both"),
    "sort_dep_difference"
  )
  testthat::expect_error(
    table_of(crowd = "all", sort_dep_reference = "others"),
    "mesos_var"
  )
  testthat::expect_error(
    unit_tables(crowd = "target", sort_dep_reference = "parent"),
    "mesos_parent_var"
  )
})
