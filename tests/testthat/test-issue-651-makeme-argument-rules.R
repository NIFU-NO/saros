# Regression guard for #651. Fifteen arguments of makeme() had no rule in
# validate_makeme_options(), so #641's error for an invalid argument never
# reached them. A value of the wrong kind was taken as FALSE, or passed on
# until something else failed: `add_n_to_dep_label = "yes"` drew no N,
# `docx_return_object = "yes"` returned a document where a chart was asked
# for, and `x_axis_label_width = "wide"` returned a plot that failed only
# when it was drawn.

# Checked by the sorting code, which knows the keys of the data in hand
checked_elsewhere <- c("sort_dep_by", "sort_indep_by", "sort_by")

table_of <- function(...) {
  makeme(data = ex_survey, dep = b_1:b_2, type = "cat_table_html", ...)
}

testthat::test_that("every argument of makeme() has a rule", {
  no_value <- c("data", "dep", "indep", "...")
  without_rule <- setdiff(
    names(formals(makeme)),
    c(rule_names(), no_value, checked_elsewhere)
  )
  testthat::expect_identical(without_rule, character())
})

testthat::test_that("the arguments left to the sorting code are checked there", {
  testthat::expect_error(table_of(sort_dep_by = 5), "sort_by")
  testthat::expect_error(
    makeme(
      data = ex_survey,
      dep = b_1,
      indep = x1_sex,
      type = "cat_table_html",
      sort_indep_by = 5
    ),
    "sort_indep_by"
  )
  # sort_by is deprecated, and says so before it is checked
  testthat::expect_error(
    suppressWarnings(table_of(sort_by = list(1))),
    "sort_by"
  )
})

testthat::test_that("the calls of the issue stop and name the argument", {
  flags <- c(
    "add_n_to_dep_label", "add_n_to_indep_label", "descend_indep",
    "hide_indep_cat_for_all_crowds_if_hidden_for_crowd",
    "error_on_duplicates", "html_interactive", "inverse",
    "docx_return_object"
  )
  for (flag in flags) {
    args <- stats::setNames(list("yes"), flag)
    testthat::expect_error(
      do.call(table_of, args),
      paste0(flag, "` must be `TRUE` or `FALSE`"),
      fixed = TRUE,
      info = flag
    )
  }

  testthat::expect_error(
    makeme(data = ex_survey, dep = b_1:b_2, x_axis_label_width = "wide"),
    "`x_axis_label_width` must be a whole number",
    fixed = TRUE
  )
  testthat::expect_error(
    makeme(data = ex_survey, dep = b_1:b_2, x_axis_label_width = -5),
    "`x_axis_label_width` must be a whole number",
    fixed = TRUE
  )
  testthat::expect_error(
    table_of(colour_2nd_binary_cat = 5),
    "`colour_2nd_binary_cat` must be `NULL` or a single colour",
    fixed = TRUE
  )
  testthat::expect_error(
    table_of(colour_2nd_binary_cat = "not a colour"),
    "`colour_2nd_binary_cat` must be `NULL` or a single colour",
    fixed = TRUE
  )
  testthat::expect_error(
    table_of(categories_treated_as_na = 5),
    "`categories_treated_as_na` must be a character vector",
    fixed = TRUE
  )
  testthat::expect_error(
    makeme(
      data = ex_survey,
      dep = b_1,
      type = "cat_plot_docx",
      docx_template = 5,
      docx_return_object = FALSE
    ),
    "`docx_template` must be `NULL`, the path to a Word file, or an rdocx object",
    fixed = TRUE
  )
})

testthat::test_that("the values these arguments take still pass", {
  # The flags, both ways
  for (value in c(TRUE, FALSE)) {
    testthat::expect_no_error(
      table_of(
        add_n_to_dep_label = value,
        add_n_to_indep_label = value,
        descend_indep = value,
        hide_indep_cat_for_all_crowds_if_hidden_for_crowd = value,
        error_on_duplicates = value,
        html_interactive = value,
        inverse = value,
        docx_return_object = value
      )
    )
  }
  testthat::expect_no_error(
    makeme(data = ex_survey, dep = b_1:b_2, x_axis_label_width = 30)
  )
  for (colour in list(NULL, "#ffffff", "white")) {
    testthat::expect_no_error(table_of(colour_2nd_binary_cat = colour))
  }
  for (categories in list(NULL, "Not at all", c("Not at all", "A bit"))) {
    testthat::expect_no_error(table_of(categories_treated_as_na = categories))
  }
  # A path is not looked for: HTML output does not read it, and a path set
  # globally need not resolve from the folder of every chunk
  testthat::expect_no_error(table_of(docx_template = "no/such/template.docx"))
  testthat::expect_no_error(table_of(docx_template = NULL))
  testthat::expect_no_error(
    makeme(
      data = ex_survey,
      dep = b_1,
      type = "cat_plot_docx",
      docx_template = officer::read_docx(),
      docx_return_object = FALSE
    )
  )
})

testthat::test_that("a value set with global_settings_set() is checked too", {
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    new = list(add_n_to_dep_label = "yes"),
    fn_name = "makeme",
    quiet = TRUE
  )
  testthat::expect_error(table_of(), "add_n_to_dep_label", fixed = TRUE)
})
