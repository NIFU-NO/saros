# Each test sets options("saros") with withr::local_options(), which restores
# the option it found when the test ends, so that the test files that run
# after this one get the settings .onLoad() left (#689).
saros_option_at_start <- getOption("saros")

test_that("global_settings_get returns NULL for non-existent settings", {
  withr::local_options(saros = NULL)

  result <- global_settings_get("makeme")
  expect_null(result)
})

test_that("global_settings_get retrieves existing settings", {
  withr::local_options(
    saros = list(makeme_defaults = list(digits = 2, showNA = "never"))
  )

  result <- global_settings_get("makeme")
  expect_equal(result, list(digits = 2, showNA = "never"))
})

test_that("global_settings_get handles different function names", {
  withr::local_options(
    saros = list(
      makeme_defaults = list(digits = 2),
      make_link_defaults = list(folder = "test"),
      fig_height_h_barchart_defaults = list(height = 10)
    )
  )

  expect_equal(global_settings_get("makeme"), list(digits = 2))
  expect_equal(global_settings_get("make_link"), list(folder = "test"))
  expect_equal(global_settings_get("fig_height_h_barchart"), list(height = 10))
})

test_that("global_settings_set starts from the package defaults when none are stored", {
  withr::local_options(saros = NULL)

  result <- global_settings_set(
    new = list(digits = 3, showNA = "always"),
    fn_name = "makeme",
    quiet = TRUE
  )

  stored <- global_settings_get("makeme")
  expect_equal(stored$digits, 3)
  expect_equal(stored$showNA, "always")
  # The rest are the package defaults
  expect_equal(
    stored,
    utils::modifyList(
      saros:::.saros.env$makeme_defaults,
      list(digits = 3, showNA = "always")
    )
  )
  # Nothing was stored before
  expect_null(result$old)
  expect_equal(result$new, stored)
})

test_that("global_settings_set updates existing settings", {
  withr::local_options(
    saros = list(makeme_defaults = list(digits = 1, color = "blue"))
  )

  result <- global_settings_set(
    new = list(digits = 5, newparam = "test"),
    fn_name = "makeme",
    quiet = TRUE
  )

  stored <- global_settings_get("makeme")
  expect_equal(stored$digits, 5)
  expect_equal(stored$color, "blue") # Should remain unchanged
  expect_equal(stored$newparam, "test") # Should be added
})

test_that("global_settings_set handles null_deletes parameter", {
  withr::local_options(
    saros = list(makeme_defaults = list(digits = 1, color = "blue", size = 10))
  )

  # Test null_deletes = FALSE (default)
  global_settings_set(
    new = list(color = NULL, newparam = "test"),
    fn_name = "makeme",
    quiet = TRUE,
    null_deletes = FALSE
  )

  stored <- global_settings_get("makeme")
  expect_null(stored$color) # Should be NULL
  expect_equal(stored$digits, 1) # Should remain
  expect_equal(stored$size, 10) # Should remain
  expect_equal(stored$newparam, "test")

  # Reset and test null_deletes = TRUE
  options(
    saros = list(makeme_defaults = list(digits = 1, color = "blue", size = 10))
  )

  global_settings_set(
    new = list(color = NULL, newparam = "test"),
    fn_name = "makeme",
    quiet = TRUE,
    null_deletes = TRUE
  )

  stored <- global_settings_get("makeme")
  expect_false("color" %in% names(stored)) # Should be deleted
  expect_equal(stored$digits, 1)
  expect_equal(stored$size, 10)
  expect_equal(stored$newparam, "test")
})

test_that("global_settings_set returns old and new values", {
  withr::local_options(
    saros = list(makeme_defaults = list(digits = 1, color = "blue"))
  )

  result <- global_settings_set(
    new = list(digits = 5),
    fn_name = "makeme",
    quiet = TRUE
  )

  expect_type(result, "list")
  expect_equal(result$old, list(digits = 1, color = "blue"))
  expect_equal(result$new, list(digits = 5, color = "blue"))
})

test_that("global_settings_reset resets to defaults", {
  withr::local_options(
    saros = list(makeme_defaults = list(digits = 5, color = "red"))
  )

  # Reset should restore to package defaults
  expect_message(
    result <- global_settings_reset(quiet = FALSE),
    "reset to package defaults"
  )

  stored <- global_settings_get("makeme")
  expect_equal(stored, saros:::.saros.env$makeme_defaults)
})

test_that("the tests above leave options('saros') as they found it", {
  expect_identical(getOption("saros"), saros_option_at_start)
})
