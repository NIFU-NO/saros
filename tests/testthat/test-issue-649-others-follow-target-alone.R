# Regression guard for #649. Since #622 the others leave out what the target
# leaves out, but only when "target" was in the same call. makeme(crowd =
# "others"), or crowd = c("others", "all"), still showed the others next to
# a hidden target, and the others and all together gave the target's result
# away by subtraction. The others now follow the target whenever they are
# asked for.

mesos_data <- function() {
  data <- saros::ex_survey
  data$f_uni <- as.character(data$f_uni)
  # Nobody at Uni of A answered b_2, so the target cannot show it
  data$b_2[data$f_uni == "Uni of A"] <- NA
  data
}

crowd_tables <- function(data, crowd, ...) {
  makeme(
    data = data,
    dep = b_1:b_3,
    type = "cat_table_html",
    table_main_question_as_header = FALSE,
    crowd = crowd,
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    simplify_output = FALSE,
    ...
  )
}

# b_1, b_2 and b_3 are labelled by city: Beijing, Brussels and Budapest
cities <- function(tbl) {
  sort(sub(".* - ", "", as.character(tbl[[".variable_label"]])))
}

testthat::test_that("the others alone leave out what the target cannot show", {
  data <- mesos_data()

  # Positive control: the target cannot show Brussels, and the others have
  # answers to it
  target <- crowd_tables(data, "target")
  testthat::expect_equal(cities(target$Target), c("Beijing", "Budapest"))
  testthat::expect_gt(sum(!is.na(data$b_2[data$f_uni != "Uni of A"])), 100)

  others <- crowd_tables(data, "others")
  testthat::expect_named(others, "Others")
  testthat::expect_equal(cities(others$Others), c("Beijing", "Budapest"))

  # The same as when the target is asked for too
  both <- crowd_tables(data, c("target", "others"))
  testthat::expect_identical(others$Others, both$Others)
})

testthat::test_that("the others and all together no longer give the target away", {
  out <- crowd_tables(mesos_data(), c("others", "all"))
  testthat::expect_named(out, c("Others", "All"))
  testthat::expect_equal(cities(out$Others), c("Beijing", "Budapest"))
  # all follows the target only when asked to, as before; without the others'
  # Brussels there is nothing to subtract it from
  testthat::expect_equal(cities(out$All), c("Beijing", "Brussels", "Budapest"))
})

testthat::test_that("a target hidden altogether hides the others asked for alone", {
  # Uni of A has 66 respondents, the others 234
  hidden <- list(hide_for_crowd_if_valid_n_below = 100)

  none <- do.call(crowd_tables, c(list(saros::ex_survey, "others"), hidden))
  testthat::expect_s3_class(none, "data.frame")
  testthat::expect_identical(dim(none), c(0L, 0L))

  all_only <- do.call(crowd_tables, c(list(saros::ex_survey, c("others", "all")), hidden))
  testthat::expect_named(all_only, "All")

  # Positive control: with a threshold the target passes, the others are back
  shown <- crowd_tables(saros::ex_survey, "others", hide_for_crowd_if_valid_n_below = 50)
  testthat::expect_named(shown, "Others")
})

testthat::test_that("calls without the others are unchanged", {
  data <- mesos_data()
  out <- crowd_tables(data, "all")
  testthat::expect_equal(cities(out$All), c("Beijing", "Brussels", "Budapest"))
  out <- crowd_tables(data, c("target", "all"))
  testthat::expect_equal(cities(out$Target), c("Beijing", "Budapest"))
  testthat::expect_equal(cities(out$All), c("Beijing", "Brussels", "Budapest"))
})

testthat::test_that("hide_for_all_crowds_if_hidden_for_crowd = 'target' now applies without the target too", {
  # The target's filtering is worked out for the others, so a rule that names
  # the target has something to go by
  out <- crowd_tables(
    mesos_data(),
    c("others", "all"),
    hide_for_all_crowds_if_hidden_for_crowd = "target"
  )
  testthat::expect_equal(cities(out$All), c("Beijing", "Budapest"))
})

testthat::test_that("hidden_note() names what the others leave out", {
  out <- crowd_tables(mesos_data(), "others", record_hidden = TRUE)
  testthat::expect_match(hidden_note(out, crowd = "others"), "Brussels", fixed = TRUE)
})
