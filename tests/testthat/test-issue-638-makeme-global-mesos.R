# makeme() validated mesos_var and mesos_group from global_settings_set() and
# computed the hide_for_crowd_if_* rules from them, but filtered the rows with
# the arguments as written in the call. With the group set globally those were
# NULL, and any crowd but "all" failed inside makeme_keep_rows() (#638).

uni_table <- function(...) {
  makeme(data = ex_survey, dep = b_1:b_3, type = "cat_table_html", ...)
}

testthat::test_that("mesos_var and mesos_group from global settings are used", {
  expected <- uni_table(
    crowd = c("target", "others", "all"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A"
  )
  testthat::expect_equal(unique(expected$Target[["Total (N)"]]), 66L)
  testthat::expect_equal(unique(expected$Others[["Total (N)"]]), 234L)

  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    list(mesos_var = "f_uni", mesos_group = "Uni of A"),
    fn_name = "makeme",
    quiet = TRUE
  )

  testthat::expect_equal(
    uni_table(crowd = c("target", "others", "all")),
    expected
  )
  testthat::expect_equal(uni_table(crowd = "target"), expected$Target)
  testthat::expect_equal(uni_table(crowd = "others"), expected$Others)
  # No crowd asked for: still everyone
  testthat::expect_equal(uni_table(), expected$All)
})

testthat::test_that("a global crowd is used with the global group", {
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    list(
      crowd = c("target", "others"),
      mesos_var = "f_uni",
      mesos_group = "Uni of A"
    ),
    fn_name = "makeme",
    quiet = TRUE
  )

  out <- uni_table()
  testthat::expect_named(out, c("Target", "Others"))
  testthat::expect_equal(unique(out$Target[["Total (N)"]]), 66L)
  testthat::expect_equal(unique(out$Others[["Total (N)"]]), 234L)
})

testthat::test_that("the call takes precedence over the global group", {
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    list(mesos_var = "f_uni", mesos_group = "Uni of A"),
    fn_name = "makeme",
    quiet = TRUE
  )

  # Uni of B has 53 respondents, Uni of A 66
  testthat::expect_equal(
    unique(uni_table(crowd = "target", mesos_group = "Uni of B")[["Total (N)"]]),
    53L
  )
  testthat::expect_equal(
    unique(uni_table(crowd = "others", mesos_group = "Uni of B")[["Total (N)"]]),
    247L
  )
})

testthat::test_that("one mesos argument may be global and the other in the call", {
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    list(mesos_var = "f_uni"),
    fn_name = "makeme",
    quiet = TRUE
  )

  testthat::expect_equal(
    unique(uni_table(crowd = "target", mesos_group = "Uni of A")[["Total (N)"]]),
    66L
  )
  # The variable alone is not enough for a target
  testthat::expect_error(
    uni_table(crowd = "target"),
    "must be specified"
  )
})

testthat::test_that("the hiding rules and the rows use the same global group", {
  # b_3 has 6 valid answers at Uni of A, and is hidden for it and its others
  sparse <- ex_survey
  sparse$b_3[which(sparse$f_uni == "Uni of A")[1:60]] <- NA

  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    list(mesos_var = "f_uni", mesos_group = "Uni of A"),
    fn_name = "makeme",
    quiet = TRUE
  )

  out <- makeme(
    data = sparse,
    dep = b_1:b_3,
    type = "cat_table_html",
    showNA = "never",
    crowd = c("target", "others", "all"),
    hide_for_crowd_if_valid_n_below = 10
  )
  testthat::expect_equal(nrow(out$Target), 2L)
  testthat::expect_equal(nrow(out$Others), 2L)
  testthat::expect_equal(nrow(out$All), 3L)
  testthat::expect_equal(unique(out$Target[["Total (N)"]]), 66L)
})

testthat::test_that("plots take the global group too", {
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    list(mesos_var = "f_uni", mesos_group = "Uni of A"),
    fn_name = "makeme",
    quiet = TRUE
  )

  plots <- makeme(
    data = ex_survey,
    dep = b_1:b_3,
    crowd = c("target", "others")
  )
  testthat::expect_named(plots, c("Target", "Others"))
  testthat::expect_equal(as.character(n_range2(plots$Target)), "66")
  testthat::expect_equal(as.character(n_range2(plots$Others)), "234")
})
