# Regression guard for #634: n_range() took `mesos_var` and `mesos_group` and
# passed them on to n_rng(), but never a crowd, and n_rng() counted
# `crowd = "all"` by default -- every row, whatever the two arguments said. A
# caption for one school's figure therefore carried the N of all schools.
# n_range() now has a `crowd` argument, and a missing crowd follows
# `mesos_group`: the target group when one is given, every row otherwise.

schools <- function() {
  data.frame(
    school = rep(c("A", "B"), c(20, 30)),
    q1 = rep(1:2, 25),
    q2 = c(rep(NA, 5), rep(1:3, 15))
  )
}

testthat::test_that("mesos_var and mesos_group select the target group", {
  d <- schools()

  # The reprex of the issue, which returned "50"
  testthat::expect_equal(
    as.character(n_range(d, dep = q1, mesos_var = "school", mesos_group = "A")),
    "20"
  )
  testthat::expect_equal(
    as.character(n_range(d, dep = q1, mesos_var = "school", mesos_group = "B")),
    "30"
  )
  # q2 is missing for 5 of A's 20, so the dependent variables differ
  testthat::expect_equal(
    as.character(
      n_range(d, dep = q1:q2, mesos_var = "school", mesos_group = "A")
    ),
    "[15-20]"
  )
})

testthat::test_that("crowd chooses between the target, the others and everyone", {
  d <- schools()
  n <- function(crowd) {
    as.character(n_range(
      d,
      dep = q1,
      mesos_var = "school",
      mesos_group = "A",
      crowd = crowd
    ))
  }

  testthat::expect_equal(n("target"), "20")
  testthat::expect_equal(n("others"), "30")
  testthat::expect_equal(n("all"), "50")
  # NULL is the default: the target, as a group was named
  testthat::expect_equal(n(NULL), "20")
  # A crowd held in a variable is looked up like any other argument
  chosen <- "others"
  testthat::expect_equal(n(chosen), "30")
})

testthat::test_that("without a mesos_group every row is counted, as before", {
  d <- schools()

  testthat::expect_equal(as.character(n_range(d, dep = q1)), "50")
  testthat::expect_equal(as.character(n_range(d, dep = q1, crowd = "all")), "50")
  # A split variable with no group chosen targets nobody
  testthat::expect_equal(
    as.character(n_range(d, dep = q1, mesos_var = "school")),
    "50"
  )
  testthat::expect_equal(
    as.character(n_range(saros::ex_survey, dep = b_1:b_3, indep = x1_sex)),
    "300"
  )
})

testthat::test_that("the target and the others add up to everyone with a mesos_var value", {
  d <- tibble::as_tibble(schools())
  d$school[c(1, 50)] <- NA
  n <- function(crowd) {
    as.integer(n_range(
      d,
      dep = q1,
      mesos_var = "school",
      mesos_group = "A",
      crowd = crowd
    ))
  }

  # A row with no school is in neither group, as in makeme()
  testthat::expect_equal(n("target"), 19L)
  testthat::expect_equal(n("others"), 29L)
  testthat::expect_equal(n("all"), 50L)
})

testthat::test_that("a group with no rows counts zero", {
  testthat::expect_equal(
    as.character(
      n_range(schools(), dep = q1, mesos_var = "school", mesos_group = "Z")
    ),
    "0"
  )
})

testthat::test_that("n_range agrees with the N of the makeme() output for the same crowd", {
  data <- saros::ex_survey
  data$b_1[1:40] <- NA

  for (crowd in c("target", "others", "all")) {
    # showNA = "never": n_range() counts those with a value, and by default
    # makeme() draws the missing as a category and counts them too
    p <- makeme(
      data = data,
      dep = b_1:b_3,
      crowd = crowd,
      mesos_var = "f_uni",
      mesos_group = "Uni of A",
      showNA = "never"
    )
    testthat::expect_equal(
      as.character(n_range(
        data,
        dep = b_1:b_3,
        mesos_var = "f_uni",
        mesos_group = "Uni of A",
        crowd = crowd
      )),
      as.character(n_range2(p)),
      info = crowd
    )
  }
})

testthat::test_that("a crowd that cannot be identified is an error, not a count of everyone", {
  d <- schools()

  # A group with no variable to look for it in
  testthat::expect_error(
    n_range(d, dep = q1, mesos_group = "A"),
    "must both be strings"
  )
  testthat::expect_error(
    n_range(d, dep = q1, crowd = "target"),
    "must both be strings"
  )
  testthat::expect_error(
    n_range(d, dep = q1, mesos_var = "school", crowd = "others"),
    "must both be strings"
  )
  testthat::expect_error(
    n_range(d, dep = q1, mesos_var = "school", mesos_group = 1),
    "must both be strings"
  )
  # A misspelled variable used to count nobody and return "0"
  testthat::expect_error(
    n_range(d, dep = q1, mesos_var = "skole", mesos_group = "A"),
    "not found"
  )
  # The error names the function the user called
  err <- testthat::expect_error(n_range(d, dep = q1, mesos_group = "A"))
  testthat::expect_equal(rlang::call_name(err$call), "n_range")
})

testthat::test_that("crowd must be a single known crowd", {
  d <- schools()
  n <- function(crowd) {
    n_range(d, dep = q1, mesos_var = "school", mesos_group = "A", crowd = crowd)
  }

  testthat::expect_error(n("targte"), "must be `NULL` or one of")
  # makeme() takes several crowds and returns a list; this returns one string
  testthat::expect_error(n(c("target", "others")), "must be `NULL` or one of")
  testthat::expect_error(n(1), "must be `NULL` or one of")
})

testthat::test_that("a global crowd setting is used unless the call gives one", {
  d <- schools()
  withr::defer(global_settings_reset(fn_name = "n_rng", quiet = TRUE))
  global_settings_set(list(crowd = "others"), fn_name = "n_rng", quiet = TRUE)

  testthat::expect_equal(
    as.character(n_range(d, dep = q1, mesos_var = "school", mesos_group = "A")),
    "30"
  )
  testthat::expect_equal(
    as.character(n_range(
      d,
      dep = q1,
      mesos_var = "school",
      mesos_group = "A",
      crowd = "target"
    )),
    "20"
  )

  global_settings_reset(fn_name = "n_rng", quiet = TRUE)
  testthat::expect_null(global_settings_get(fn_name = "n_rng")$crowd)
  testthat::expect_equal(
    as.character(n_range(d, dep = q1, mesos_var = "school", mesos_group = "A")),
    "20"
  )
})

testthat::test_that("n_rng infers the crowd the same way", {
  d <- schools()

  testthat::expect_equal(as.character(n_rng(d, dep = "q1")), "50")
  testthat::expect_equal(
    as.character(n_rng(d, dep = "q1", mesos_var = "school", mesos_group = "A")),
    "20"
  )
  testthat::expect_equal(
    resolve_n_rng_crowd(d, mesos_var = "school", mesos_group = "A"),
    "target"
  )
  testthat::expect_equal(resolve_n_rng_crowd(d, mesos_var = "school"), "all")
  testthat::expect_equal(
    resolve_n_rng_crowd(d, crowd = "all", mesos_group = "A"),
    "all"
  )
})
