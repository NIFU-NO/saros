# makeme() resolved `translations` as a whole: a list given in the call replaced
# the default list, so every entry it did not name became NULL. The result was
# an error that did not mention `translations`, or text that went missing. The
# same list set with global_settings_set() was merged into the defaults (#637).

uni_table <- function(...) {
  makeme(data = ex_survey, dep = b_1:b_3, type = "cat_table_html", table_main_question_as_header = FALSE, ...)
}

testthat::test_that("a partial list changes only the entries it names", {
  # The wide table has no data label heading, so this is the default output.
  # Was: `.fn` must return a character vector, not NULL.
  testthat::expect_equal(
    uni_table(translations = list(table_heading_data_label = "pct")),
    uni_table()
  )

  # The long table, used above n_categories_limit, has both headings
  long <- uni_table(
    n_categories_limit = 2,
    translations = list(table_heading_data_label = "pct")
  )
  testthat::expect_named(
    long,
    c(".variable_label", ".category", "pct", "Total (N)")
  )
})

testthat::test_that("the N keeps its default prefix and suffix", {
  out <- uni_table(
    add_n_to_dep_label = TRUE,
    translations = list(table_heading_N = "N")
  )
  testthat::expect_true("N" %in% names(out))
  testthat::expect_false("Total (N)" %in% names(out))
  # Was "Budapest300"
  testthat::expect_setequal(
    as.character(out$.variable_label),
    c("Budapest (N = 300)", "Brussels (N = 300)", "Beijing (N = 300)")
  )
})

testthat::test_that("plots keep the default prefix and suffix too", {
  plot <- makeme(
    data = ex_survey,
    dep = b_1:b_3,
    add_n_to_dep_label = TRUE,
    translations = list(table_heading_N = "N")
  )
  testthat::expect_setequal(
    levels(plot$data$.variable_label),
    c("Budapest (N = 300)", "Brussels (N = 300)", "Beijing (N = 300)")
  )
})

testthat::test_that("totals keep their default name", {
  out <- makeme(
    data = ex_survey,
    dep = b_1,
    indep = x1_sex,
    type = "cat_table_html",
    table_main_question_as_header = FALSE,
    totals = TRUE,
    translations = list(crowd_target = "Uni of A")
  )
  testthat::expect_setequal(
    as.character(out$Gender),
    c("Males", "Females", "Everyone")
  )
})

testthat::test_that("sigtest_table_html keeps its default headers", {
  out <- makeme(
    data = ex_survey,
    dep = b_1:b_3,
    indep = x1_sex,
    type = "sigtest_table_html",
    translations = list(table_heading_N = "N")
  )
  testthat::expect_true(all(c("Var 1", "Var 2") %in% names(out)))
})

testthat::test_that("a crowd left out keeps its default name", {
  out <- uni_table(
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    translations = list(crowd_target = "Uni of A")
  )
  testthat::expect_named(out, c("Uni of A", "Others"))
})

testthat::test_that("an empty list and a complete list give the default output", {
  expected <- uni_table()
  testthat::expect_equal(uni_table(translations = list()), expected)
  testthat::expect_equal(
    uni_table(translations = eval(formals(makeme)$translations)),
    expected
  )
})

testthat::test_that("an entry that is not among the defaults is passed on", {
  out <- makeme(
    data = ex_survey,
    dep = c_1:c_2,
    indep = x1_sex,
    type = "int_table_html",
    table_main_question_as_header = FALSE,
    totals = TRUE,
    translations = list(totals_name = "Sum")
  )
  testthat::expect_true("Sum" %in% as.character(out$Gender))
})

testthat::test_that("the call is merged onto the global setting, entry by entry", {
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    list(translations = list(table_heading_N = "Antall", by_total = "Alle")),
    fn_name = "makeme",
    quiet = TRUE
  )
  sex_table <- function(...) {
    makeme(
      data = ex_survey,
      dep = b_1,
      indep = x1_sex,
      type = "cat_table_html",
      table_main_question_as_header = FALSE,
      totals = TRUE,
      ...
    )
  }

  global_only <- sex_table()
  testthat::expect_true("Antall" %in% names(global_only))
  testthat::expect_true("Alle" %in% as.character(global_only$Gender))

  # The call wins for the entry it names, and only for that one
  out <- sex_table(translations = list(table_heading_N = "N"))
  testthat::expect_true("N" %in% names(out))
  testthat::expect_false("Antall" %in% names(out))
  testthat::expect_true("Alle" %in% as.character(out$Gender))
  # Neither the global setting nor the call names this one
  testthat::expect_true("Not at all (%)" %in% names(out))
})

testthat::test_that("merge_translations() layers the call on the global setting on the default", {
  default <- list(a = "default", b = "default")

  testthat::expect_identical(
    merge_translations(list(b = "call"), default = default),
    list(a = "default", b = "call")
  )
  testthat::expect_identical(
    merge_translations(
      list(b = "call"),
      global = list(a = "global", b = "global"),
      default = default
    ),
    list(a = "global", b = "call")
  )
  testthat::expect_identical(
    merge_translations(list(c = "new"), default = default),
    list(a = "default", b = "default", c = "new")
  )
  testthat::expect_identical(
    merge_translations(list(), default = default),
    default
  )
  # Entries without a name cannot be looked up, and are left out
  testthat::expect_identical(
    merge_translations(list("stray", b = "call"), default = default),
    list(a = "default", b = "call")
  )
})

testthat::test_that("merge_translations() leaves invalid input for the validation to report", {
  default <- list(a = "default", b = "default")

  # Anything but a bare list is returned as it came
  testthat::expect_identical(merge_translations("x", default = default), "x")
  testthat::expect_null(merge_translations(NULL, default = default))
  testthat::expect_identical(
    merge_translations(c(b = "call"), default = default),
    c(b = "call")
  )
  # A NULL entry stays, so that it is not mistaken for a valid list
  testthat::expect_identical(
    merge_translations(list(b = NULL), default = default),
    list(a = "default", b = NULL)
  )
  # A global setting that is not a list is skipped
  testthat::expect_identical(
    merge_translations(list(b = "call"), global = "oops", default = default),
    list(a = "default", b = "call")
  )
})
