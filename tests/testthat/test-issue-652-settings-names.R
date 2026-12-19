# Regression guard for #652. n_range() reads the settings stored under the
# name of the internal n_rng(), so global_settings_set(fn_name = "n_range")
# was accepted and never read. A name that does not exist failed with an
# error from utils::modifyList(), and global_settings_reset() reported it as
# reset. ?global_settings_set listed three of the eleven names.

count_others <- function() {
  as.character(n_range(
    saros::ex_survey,
    dep = b_1,
    mesos_var = "f_uni",
    mesos_group = "Uni of A"
  ))
}

testthat::test_that("settings set for n_range are read by n_range()", {
  withr::defer(global_settings_reset(fn_name = "n_rng", quiet = TRUE))

  # Uni of A has 66 respondents and the others 234
  testthat::expect_equal(count_others(), "66")
  global_settings_set(
    new = list(crowd = "others"),
    fn_name = "n_range",
    quiet = TRUE
  )
  testthat::expect_equal(count_others(), "234")
})

testthat::test_that("n_rng is another name for the same settings", {
  withr::defer(global_settings_reset(fn_name = "n_rng", quiet = TRUE))

  global_settings_set(
    new = list(crowd = "others"),
    fn_name = "n_rng",
    quiet = TRUE
  )
  testthat::expect_equal(count_others(), "234")
  testthat::expect_identical(
    global_settings_get(fn_name = "n_range"),
    global_settings_get(fn_name = "n_rng")
  )
  testthat::expect_identical(global_settings_get(fn_name = "n_range")$crowd, "others")

  # Reset under either name resets both
  global_settings_reset(fn_name = "n_range", quiet = TRUE)
  testthat::expect_null(global_settings_get(fn_name = "n_rng")$crowd)
  testthat::expect_equal(count_others(), "66")
})

testthat::test_that("the captions of n_range2() follow the same settings", {
  withr::defer(global_settings_reset(fn_name = "n_rng", quiet = TRUE))

  global_settings_set(
    new = list(glue_template_1 = "n={n}"),
    fn_name = "n_range",
    quiet = TRUE
  )
  testthat::expect_equal(
    n_range2(makeme(saros::ex_survey, dep = b_1)),
    "n=300"
  )
})

testthat::test_that("a name that is not a settings name is an error", {
  before <- getOption("saros")

  for (call in list(
    quote(global_settings_set(new = list(digits = 1), fn_name = "makme", quiet = TRUE)),
    quote(global_settings_get(fn_name = "makme")),
    quote(global_settings_reset(fn_name = "makme", quiet = TRUE))
  )) {
    err <- testthat::expect_error(eval(call), class = "rlang_error")
    testthat::expect_match(conditionMessage(err), "fn_name", fixed = TRUE)
    testthat::expect_match(conditionMessage(err), "makme", fixed = TRUE)
    # The error lists the names there are
    testthat::expect_match(conditionMessage(err), "\"makeme\"", fixed = TRUE)
    testthat::expect_match(conditionMessage(err), "\"n_range\"", fixed = TRUE)
  }
  # Nothing was written: reset used to store NULL under the misspelt name
  testthat::expect_identical(getOption("saros"), before)
  testthat::expect_false("makme_defaults" %in% names(getOption("saros")))

  testthat::expect_error(
    global_settings_get(fn_name = c("makeme", "girafe")),
    "single string"
  )
  testthat::expect_error(global_settings_get(fn_name = NULL), "single string")
})

testthat::test_that("every name the documentation lists is a settings name, and the reverse", {
  page <- testthat::test_path("..", "..", "man", "global_settings_set.Rd")
  rd <- if (file.exists(page)) {
    tools::parse_Rd(page)
  } else {
    tools::Rd_db("saros")[["global_settings_set.Rd"]]
  }
  flatten <- function(x) {
    if (is.character(x)) {
      return(paste(x, collapse = ""))
    }
    paste(vapply(x, flatten, character(1)), collapse = "")
  }
  tags <- vapply(rd, function(x) rlang::`%||%`(attr(x, "Rd_tag"), ""), character(1))
  items <- Filter(
    function(item) {
      identical(attr(item, "Rd_tag"), "\\item") &&
        identical(trimws(flatten(item[[1]])), "fn_name")
    },
    rd[[which(tags == "\\arguments")]]
  )
  testthat::expect_length(items, 1)
  text <- flatten(items[[1]][[2]])
  documented <- unique(gsub("\"", "", regmatches(text, gregexpr("\"[a-z_]+\"", text))[[1]]))

  # Every name of a store, and "n_range" for the settings of n_range()
  names_there_are <- c(saros:::settings_store_names(), "n_range")
  testthat::expect_setequal(documented, names_there_are)
  testthat::expect_gte(length(names_there_are), 11L)

  # Each of them works
  for (name in names_there_are) {
    testthat::expect_type(global_settings_get(fn_name = name), "list")
  }
})
