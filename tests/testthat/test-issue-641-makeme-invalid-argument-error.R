# makeme() warned that an invalid argument "is invalid ... Using default", and
# then used the invalid value all the same: validate_makeme_options() returned
# the arguments with the default filled in, and its only caller threw the
# return value away. `digits = 1.5` printed 141.2 for 46 %, behind a warning
# that said the default 0 was in use. An invalid argument now stops the call
# (#641).

uni_table <- function(...) {
  makeme(data = ex_survey, dep = b_1:b_3, type = "cat_table_html", ...)
}

# A full set of valid arguments, as validate_makeme_options() receives it
valid_params <- function() {
  no_default <- c("data", "dep", "indep", "...")
  params <- lapply(
    formals(makeme)[!names(formals(makeme)) %in% no_default],
    eval
  )
  params$data <- ex_survey
  params$type <- "cat_table_html"
  params
}

# The names of the rules, read from the `arg_params <- list(...)` assignment
rule_names <- function() {
  found <- NULL
  walk <- function(expr) {
    if (!is.call(expr)) {
      return(invisible())
    }
    if (
      identical(expr[[1]], as.name("<-")) &&
        identical(expr[[2]], as.name("arg_params"))
    ) {
      found <<- setdiff(names(expr[[3]]), "")
    }
    for (part in as.list(expr)[-1]) {
      if (is.call(part)) walk(part)
    }
  }
  walk(body(validate_makeme_options))
  found
}

testthat::test_that("the calls of the issue stop instead of returning wrong output", {
  # Printed 141.2 for 46 %
  testthat::expect_error(uni_table(digits = 1.5), "digits.*must be a whole number")
  # Printed 46.333333
  testthat::expect_error(uni_table(digits = -1), "digits.*must be a whole number")
  # Returned an empty data frame
  testthat::expect_error(
    uni_table(hide_for_crowd_if_valid_n_below = "ten"),
    "hide_for_crowd_if_valid_n_below.*must be a whole number"
  )
  # Drew the plot without any data label
  testthat::expect_error(
    makeme(data = ex_survey, dep = b_1:b_3, hide_label_if_prop_below = 5),
    "hide_label_if_prop_below.*must be a number from 0 to 1"
  )
  # Stopped further on, with "invalid format '%.two'"
  testthat::expect_error(uni_table(digits = "two"), "digits.*must be a whole number")
  # Stopped further on, with "argument is not interpretable as logical"
  testthat::expect_error(uni_table(descend = "no"), "descend.*must be .TRUE. or .FALSE.")
})

testthat::test_that("the error says what was supplied and where it may come from", {
  testthat::expect_error(uni_table(digits = 1.5), "You supplied a number: 1.5")
  testthat::expect_error(uni_table(digits = "two"), "You supplied a string: \"two\"")
  testthat::expect_error(uni_table(digits = 1.5), "global_settings_set")
  # It is makeme() that the user called
  cnd <- rlang::catch_cnd(uni_table(digits = 1.5), classes = "error")
  testthat::expect_identical(rlang::call_name(cnd$call), "makeme")
})

testthat::test_that("the other checks of the function are attributed to makeme() too", {
  cnd <- rlang::catch_cnd(uni_table(crowd = "target"), classes = "error")
  testthat::expect_match(conditionMessage(cnd), "must be specified")
  testthat::expect_identical(rlang::call_name(cnd$call), "makeme")

  cnd <- rlang::catch_cnd(
    uni_table(crowd = "target", mesos_var = "f_uni", mesos_group = "Uni of Z"),
    classes = "error"
  )
  testthat::expect_match(conditionMessage(cnd), "must be a value found in")
  testthat::expect_identical(rlang::call_name(cnd$call), "makeme")
})

testthat::test_that("the first thing signalled is the error, not a warning", {
  cnd <- rlang::catch_cnd(uni_table(digits = 1.5), classes = "condition")
  testthat::expect_s3_class(cnd, "error")
})

testthat::test_that("an invalid global setting stops the call too", {
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(list(digits = "two"), fn_name = "makeme", quiet = TRUE)
  testthat::expect_error(uni_table(), "digits.*must be a whole number")
  # The call can still put it right
  testthat::expect_no_error(uni_table(digits = 0))
})

testthat::test_that("an enumerated argument lists its values", {
  testthat::expect_error(
    uni_table(showNA = "sometimes"),
    "showNA.*must be one of \"ifany\", \"always\", or \"never\""
  )
  testthat::expect_error(
    uni_table(data_label = "percent"),
    "data_label.*must be one of \"percentage_bare\""
  )
  testthat::expect_error(
    uni_table(
      crowd = c("target", "alll"),
      mesos_var = "f_uni",
      mesos_group = "Uni of A"
    ),
    "crowd.*must be one or more of \"target\", \"others\", and \"all\""
  )
})

testthat::test_that("NA and NULL are reported like any other invalid value", {
  # `NA >= 0` is NA, which used to break the check itself
  testthat::expect_error(uni_table(digits = NA_real_), "digits.*must be a whole number")
  testthat::expect_error(uni_table(totals = NA), "totals.*must be .TRUE. or .FALSE.")
  testthat::expect_error(uni_table(font_family = NULL), "font_family.*must be a string")
})

testthat::test_that("an invalid translations is an error", {
  testthat::expect_error(uni_table(translations = "x"), "translations.*must be a list")
  testthat::expect_error(
    uni_table(translations = list(by_total = NULL)),
    "translations.*must be a list"
  )
  testthat::expect_error(
    uni_table(translations = list(by_total = 1)),
    "translations.*must be a list"
  )
})

testthat::test_that("valid arguments pass in silence", {
  testthat::expect_no_condition(validate_makeme_options(valid_params()))
  testthat::expect_no_warning(uni_table())
  testthat::expect_no_warning(
    uni_table(
      digits = 1,
      totals = FALSE,
      table_wide = TRUE,
      n_categories_limit = 12,
      hide_label_if_prop_below = 0,
      hide_for_crowd_if_valid_n_below = 10,
      hide_for_all_crowds_if_hidden_for_crowd = NULL,
      showNA = "never",
      data_label = "percentage",
      label_separator = NULL,
      labels_always_at_top = "Bejing",
      colour_palette = c("red", "#00ff00", "blue"),
      colour_na = NULL,
      font_family = "serif",
      label_font_size = 8,
      plot_height = 12.5,
      translations = list(table_heading_N = "N")
    )
  )
})

testthat::test_that("the arguments come back unchanged", {
  params <- valid_params()
  testthat::expect_identical(validate_makeme_options(params), params)
})

testthat::test_that("every rule stops the call and says what it expects", {
  rules <- rule_names()
  testthat::expect_true(length(rules) > 40)

  # An object no rule accepts
  bogus <- structure(list(), class = "bogus")
  for (rule in rules) {
    params <- valid_params()
    params[[rule]] <- bogus
    cnd <- rlang::catch_cnd(validate_makeme_options(params), classes = "error")
    msg <- cli::ansi_strip(conditionMessage(cnd))
    testthat::expect_match(msg, paste0("`", rule, "` must be \\S"), info = rule)
    # A rule without a description would read "must be ."
    testthat::expect_no_match(msg, "must be \\.", info = rule)
  }
})
