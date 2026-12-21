# global_settings_set() merged `new` onto the settings stored in
# options("saros"), and failed in utils::modifyList() when there were none, as
# after options(saros = NULL) (#689).

testthat::test_that("global_settings_set() works after options(saros = NULL)", {
  withr::local_options(saros = NULL)
  testthat::expect_no_error(
    global_settings_set(new = list(digits = 1), fn_name = "makeme", quiet = TRUE)
  )
  testthat::expect_equal(global_settings_get("makeme")$digits, 1)
})

testthat::test_that("makeme() takes the setting and the package defaults for the rest", {
  withr::local_options(saros = NULL)
  global_settings_set(new = list(digits = 1), fn_name = "makeme", quiet = TRUE)
  testthat::expect_identical(
    makeme(data = ex_survey, dep = b_1, type = "cat_table_html"),
    makeme(data = ex_survey, dep = b_1, type = "cat_table_html", digits = 1)
  )
})

testthat::test_that("the other settings stores start from their defaults too", {
  withr::local_options(saros = NULL)
  global_settings_set(
    new = list(folder = "x"),
    fn_name = "make_link",
    quiet = TRUE
  )
  stored <- global_settings_get("make_link")
  testthat::expect_equal(stored$folder, "x")
  testthat::expect_equal(
    stored[names(stored) != "folder"],
    saros:::.saros.env$make_link_defaults[
      names(saros:::.saros.env$make_link_defaults) != "folder"
    ]
  )
})
