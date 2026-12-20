# #664: hide a question for a crowd when its answers come from too few of
# the units of the group, such as the study programmes of an institution.

# Institution A has four programmes: p1-p3 have respondents, p4 has none and
# is not in the data. Institution B has two, p5 and p6.
# q: answered in p1 (3), p2 (1); p3 did not answer it.
# q2: answered by everyone.
coverage_data <- function() {
  data.frame(
    inst = c("A", "A", "A", "A", "A", "A", "B", "B", "B", "B"),
    prog = c("p1", "p1", "p1", "p2", "p2", "p3", "p5", "p5", "p6", "p6"),
    q = factor(c("a", "b", "a", "b", NA, NA, "a", "b", "a", "b")),
    q2 = factor(c("a", "b", "a", "b", "a", "b", "a", "b", "a", "b"))
  )
}
programmes <- data.frame(inst = c("A", "B"), units = c(4, 2))

coverage_hidden <- function(crowd = "target", ...) {
  keep_cols(
    data = coverage_data(),
    dep = c("q", "q2"),
    crowd = crowd,
    mesos_var = "inst",
    mesos_group = "A",
    hide_coverage_unit_var = "prog",
    ...
  )$hidden
}

testthat::test_that("hide_for_crowd_if_units_below counts the units with answers", {
  out <- coverage_hidden(hide_for_crowd_if_units_below = 3)
  testthat::expect_equal(out$variable, "q")
  testthat::expect_equal(out$rule, "hide_for_crowd_if_units_below")
  testthat::expect_equal(c(out$threshold, out$value), c(3, 2))
  testthat::expect_equal(nrow(coverage_hidden(hide_for_crowd_if_units_below = 2)), 0)

  # A unit counts from hide_coverage_unit_min_n valid answers: for q, p2
  # has one; for q2, p1 and p2 have two or more
  out <- coverage_hidden(
    hide_for_crowd_if_units_below = 2,
    hide_coverage_unit_min_n = 2
  )
  testthat::expect_equal(out$variable, "q")
  testthat::expect_equal(out$value, 1)

  # Categories treated as NA are not valid answers
  data <- coverage_data()
  levels(data$q) <- c("a", "DK")
  out <- keep_cols(
    data = data,
    dep = "q",
    crowd = "target",
    mesos_var = "inst",
    mesos_group = "A",
    hide_coverage_unit_var = "prog",
    hide_for_crowd_if_units_below = 2,
    categories_treated_as_na = "DK"
  )$hidden
  # p1 has "a"; p2 has only "DK"
  testthat::expect_equal(out$value, 1)
})

testthat::test_that("the coverage counts the units that exist but have no answers", {
  # A: q from p1 and p2, of 4 programmes; q2 from p1-p3
  out <- coverage_hidden(
    hide_for_crowd_if_unit_coverage_below = 0.5 + 1e-9,
    hide_coverage_units = programmes
  )
  testthat::expect_equal(out$variable, "q")
  testthat::expect_equal(out$rule, "hide_for_crowd_if_unit_coverage_below")
  testthat::expect_identical(out$value, 2 / 4)
  # At the limit it is shown
  testthat::expect_equal(
    nrow(coverage_hidden(
      hide_for_crowd_if_unit_coverage_below = 0.5,
      hide_coverage_units = programmes
    )),
    0
  )
  out <- coverage_hidden(
    hide_for_crowd_if_unit_coverage_below = 0.8,
    hide_coverage_units = programmes
  )
  testthat::expect_equal(out$value, c(2 / 4, 3 / 4))

  # The others are B, with both programmes answering; all has 4 of 6
  testthat::expect_equal(
    nrow(coverage_hidden(
      crowd = "others",
      hide_for_crowd_if_unit_coverage_below = 1,
      hide_coverage_units = programmes
    )),
    0
  )
  out <- coverage_hidden(
    crowd = "all",
    hide_for_crowd_if_unit_coverage_below = 0.8,
    hide_coverage_units = programmes
  )
  testthat::expect_equal(out$variable, "q")
  testthat::expect_equal(out$value, 4 / 6)

  # Without the numbers of units, the units are those among the
  # respondents: p1-p3 for A
  out <- coverage_hidden(hide_for_crowd_if_unit_coverage_below = 0.8)
  testthat::expect_equal(out$variable, "q")
  testthat::expect_equal(out$value, 2 / 3)
})

testthat::test_that("the rule can be limited to some questions", {
  out <- coverage_hidden(
    hide_for_crowd_if_unit_coverage_below = c(q2 = 0.8, 0),
    hide_coverage_units = programmes
  )
  testthat::expect_equal(out$variable, "q2")
})

testthat::test_that("the reports of the units themselves are not affected", {
  out <- keep_cols(
    data = coverage_data(),
    dep = c("q", "q2"),
    crowd = "target",
    mesos_var = "prog",
    mesos_group = "p2",
    hide_coverage_unit_var = "prog",
    hide_for_crowd_if_units_below = 5,
    hide_for_crowd_if_unit_coverage_below = 1,
    hide_coverage_units = programmes
  )$hidden
  testthat::expect_equal(nrow(out), 0)
})

testthat::test_that("missing units, unit column or group numbers are errors", {
  testthat::expect_error(
    keep_cols(
      data = coverage_data(),
      dep = "q",
      hide_for_crowd_if_units_below = 2
    ),
    "must name the column of the units"
  )
  testthat::expect_error(
    keep_cols(
      data = coverage_data(),
      dep = "q",
      hide_coverage_unit_var = "programme",
      hide_for_crowd_if_units_below = 2
    ),
    "is not a column of `data`"
  )
  testthat::expect_error(
    coverage_hidden(
      crowd = "all",
      hide_for_crowd_if_unit_coverage_below = 0.5,
      hide_coverage_units = programmes[1, ]
    ),
    "no number of units for the group \"B\""
  )
  # Not looked at while the rules are off
  testthat::expect_no_error(
    keep_cols(data = coverage_data(), dep = "q", hide_coverage_units = programmes[1, ])
  )
})

testthat::test_that("makeme() hides the question for the target, and the others follow", {
  data <- coverage_data()
  out <- makeme(
    data = data,
    dep = c(q, q2),
    crowd = c("target", "others"),
    mesos_var = "inst",
    mesos_group = "A",
    hide_for_crowd_if_unit_coverage_below = 0.6,
    hide_coverage_unit_var = "prog",
    hide_coverage_units = programmes,
    record_hidden = TRUE
  )
  testthat::expect_length(out, 2)
  hidden <- attr(out, "saros_hidden")$hidden
  testthat::expect_equal(hidden$target, "q")
  testthat::expect_equal(hidden$others, "q")
})

testthat::test_that("the arguments of the coverage rules are validated", {
  call_with <- function(...) {
    makeme(data = coverage_data(), dep = c(q, q2), ...)
  }
  testthat::expect_error(call_with(hide_for_crowd_if_units_below = 1.5), "whole number")
  testthat::expect_error(call_with(hide_for_crowd_if_unit_coverage_below = 2), "a share between 0 and 1")
  testthat::expect_error(call_with(hide_coverage_unit_var = 1), "hide_coverage_unit_var")
  testthat::expect_error(
    call_with(hide_coverage_units = data.frame(inst = "A", n = 1)),
    "hide_coverage_units"
  )
  testthat::expect_error(
    call_with(hide_coverage_units = data.frame(inst = "A", units = NA_real_)),
    "hide_coverage_units"
  )
  testthat::expect_error(call_with(hide_coverage_unit_min_n = 0), "hide_coverage_unit_min_n")
  testthat::expect_error(
    call_with(hide_for_crowd_if_units_below = 2),
    "must name the column of the units"
  )
})
