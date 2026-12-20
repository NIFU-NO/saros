# #663: hide_for_crowd_if_valid_prop_below hides a variable for a crowd when
# the share of those who could have answered it who did is below a limit.

# Six respondents of group x and two of y. r7 and r8 answered nothing.
share_data <- function() {
  data.frame(
    q1 = factor(c("a", "b", "c", NA, NA, NA, NA, NA)),
    q2 = factor(c("a", "b", "c", "a", "b", "DK", NA, NA)),
    g = c("x", "x", "x", "x", "x", "x", "y", "y")
  )
}

hidden_by_share <- function(...) {
  keep_cols(data = share_data(), dep = c("q1", "q2"), ...)$hidden
}

testthat::test_that("the share is compared without rounding: just below, at and just above the limit", {
  # Asked: the six who answered q1 or q2. q1 has 3 of 6 = 0.5
  testthat::expect_equal(nrow(hidden_by_share(hide_for_crowd_if_valid_prop_below = 0.5 - 1e-9)), 0)
  testthat::expect_equal(nrow(hidden_by_share(hide_for_crowd_if_valid_prop_below = 0.5)), 0)
  out <- hidden_by_share(hide_for_crowd_if_valid_prop_below = 0.5 + 1e-9)
  testthat::expect_equal(out$variable, "q1")
  testthat::expect_equal(out$rule, "hide_for_crowd_if_valid_prop_below")
  testthat::expect_equal(out$threshold, 0.5 + 1e-9)
  testthat::expect_identical(out$value, 3 / 6)

  # A share that is not a round number, e.g. 2/3, is not rounded either
  d <- data.frame(q = factor(c("a", "b", NA)), r = factor(c("a", "a", "a")))
  testthat::expect_equal(
    nrow(keep_cols(d, dep = c("q", "r"), hide_for_crowd_if_valid_prop_below = 2 / 3)$hidden),
    0
  )
  testthat::expect_equal(
    keep_cols(d, dep = c("q", "r"), hide_for_crowd_if_valid_prop_below = 0.667)$hidden$variable,
    "q"
  )
})

testthat::test_that("the numerator is the valid answers or all answers", {
  # q2: 6 answers, one of them "DK"
  out <- hidden_by_share(
    hide_for_crowd_if_valid_prop_below = 0.9,
    categories_treated_as_na = "DK"
  )
  testthat::expect_equal(out$variable, c("q1", "q2"))
  testthat::expect_equal(out$value, c(3 / 6, 5 / 6))

  out <- hidden_by_share(
    hide_for_crowd_if_valid_prop_below = 0.9,
    hide_prop_numerator = "all",
    categories_treated_as_na = "DK"
  )
  testthat::expect_equal(out$variable, "q1")
})

testthat::test_that("the denominator is those asked, the respondents, or group sizes", {
  # Asked: those who answered q1 or q2, 6 of the 8
  testthat::expect_equal(
    hidden_by_share(hide_for_crowd_if_valid_prop_below = 0.6)$value,
    3 / 6
  )
  # Respondents: all 8 rows
  out <- hidden_by_share(
    hide_for_crowd_if_valid_prop_below = 0.8,
    hide_prop_denominator = "respondents"
  )
  testthat::expect_equal(out$variable, c("q1", "q2"))
  testthat::expect_equal(out$value, c(3 / 8, 6 / 8))

  # Group sizes: the target has its own, the others the sum of the rest, all
  # the sum of all
  sizes <- data.frame(g = c("x", "y", "z"), size = c(12, 4, 4))
  by_crowd <- function(crowd) {
    hidden_by_share(
      crowd = crowd,
      mesos_var = "g",
      mesos_group = "x",
      hide_for_crowd_if_valid_prop_below = 1,
      hide_prop_denominator = sizes
    )
  }
  testthat::expect_equal(by_crowd("target")$value, c(3 / 12, 6 / 12))
  # The others, y, have no answers: no share, and hidden as all NA
  testthat::expect_equal(by_crowd("others")$rule, c("no_valid_answers", "no_valid_answers"))
  testthat::expect_equal(by_crowd("all")$value, c(3 / 20, 6 / 20))

  # Without mesos_var, every crowd has the sum of the sizes
  testthat::expect_equal(
    hidden_by_share(
      hide_for_crowd_if_valid_prop_below = 1,
      hide_prop_denominator = sizes
    )$value,
    c(3 / 20, 6 / 20)
  )
})

testthat::test_that("a group without a size is an error that names it", {
  sizes <- data.frame(g = "x", size = 12)
  testthat::expect_error(
    hidden_by_share(
      crowd = "all",
      mesos_var = "g",
      mesos_group = "x",
      hide_for_crowd_if_valid_prop_below = 0.5,
      hide_prop_denominator = sizes
    ),
    "no size for the group \"y\""
  )
  testthat::expect_error(
    hidden_by_share(
      crowd = "target",
      mesos_var = "g",
      mesos_group = "w",
      hide_for_crowd_if_valid_prop_below = 0.5,
      hide_prop_denominator = data.frame(g = "y", size = 1)
    ),
    "no size for the group \"w\""
  )
  testthat::expect_error(
    hidden_by_share(
      crowd = "all",
      mesos_var = "g",
      mesos_group = "x",
      hide_for_crowd_if_valid_prop_below = 0.5,
      hide_prop_denominator = data.frame(unit = c("x", "y"), size = 1)
    ),
    "must have a column `g`"
  )
  testthat::expect_error(
    hidden_by_share(
      crowd = "all",
      mesos_var = "g",
      mesos_group = "x",
      hide_for_crowd_if_valid_prop_below = 0.5,
      hide_prop_denominator = data.frame(g = c("x", "x", "y"), size = 1)
    ),
    "more than one size for \"x\""
  )
  # The denominator is not looked at while the rule is off
  testthat::expect_no_error(
    hidden_by_share(
      crowd = "all",
      mesos_var = "g",
      mesos_group = "x",
      hide_prop_denominator = data.frame(unit = "x", size = 1)
    )
  )
})

testthat::test_that("makeme() hides a follow-up question for the crowds where too few answered it", {
  data <- ex_survey
  # A follow-up question that few at "Uni of A" answered
  follow_up <- data$f_uni == "Uni of A"
  data$b_3[follow_up][-(1:5)] <- NA
  out <- makeme(
    data = data,
    dep = b_1:b_3,
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    hide_for_crowd_if_valid_prop_below = c(b_3 = 0.5, 0)
  )
  testthat::expect_length(out, 2)
  for (crowd_out in out) {
    testthat::expect_setequal(
      as.character(unique(crowd_out$data$.variable_name)),
      c("b_1", "b_2")
    )
  }
  # Without the rule, b_3 is shown
  out <- makeme(
    data = data,
    dep = b_1:b_3,
    crowd = "target",
    mesos_var = "f_uni",
    mesos_group = "Uni of A"
  )
  testthat::expect_true("b_3" %in% as.character(out$data$.variable_name))

  # The call stops for a group without a size, naming it
  testthat::expect_error(
    makeme(
      data = data,
      dep = b_1:b_3,
      crowd = "target",
      mesos_var = "f_uni",
      mesos_group = "Uni of A",
      hide_for_crowd_if_valid_prop_below = 0.5,
      hide_prop_denominator = data.frame(f_uni = "Uni of B", size = 100)
    ),
    "Uni of A"
  )
})

testthat::test_that("the arguments of the share rule are validated", {
  call_with <- function(...) {
    makeme(data = ex_survey, dep = b_1:b_2, ...)
  }
  testthat::expect_error(call_with(hide_for_crowd_if_valid_prop_below = 1.5), "a share between 0 and 1")
  testthat::expect_error(call_with(hide_for_crowd_if_valid_prop_below = -0.1), "a share between 0 and 1")
  testthat::expect_error(call_with(hide_for_crowd_if_valid_prop_below = c(b_1 = 0.5, b_1 = 0.2)), "a share between 0 and 1")
  testthat::expect_error(
    call_with(hide_for_crowd_if_valid_prop_below = c(nope = 0.5)),
    "not in `data`"
  )
  testthat::expect_error(call_with(hide_prop_numerator = "any"), "hide_prop_numerator")
  testthat::expect_error(call_with(hide_prop_denominator = "everyone"), "hide_prop_denominator")
  testthat::expect_error(call_with(hide_prop_denominator = data.frame(f_uni = "a", n = 1)), "hide_prop_denominator")
  testthat::expect_error(call_with(hide_prop_denominator = data.frame(f_uni = "a", size = -1)), "hide_prop_denominator")
  testthat::expect_error(call_with(hide_prop_denominator = data.frame(size = 1)), "hide_prop_denominator")
  # A share may have decimals, unlike the counts
  testthat::expect_no_error(call_with(hide_for_crowd_if_valid_prop_below = 0.25))
  testthat::expect_error(call_with(hide_for_crowd_if_valid_n_below = 0.25), "whole number")
})
