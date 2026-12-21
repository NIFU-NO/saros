# The columns of a summary were listed in three places, and a new column that
# was not added to `summary_data_sort2` was taken for an independent variable.
# They are now listed once, in summary_columns(), and the summary records its
# independent variables (#714).

test_that("the columns a summary is sorted by are as before", {
  expect_identical(
    .saros.env$summary_data_sort2,
    c(
      ".variable_name", ".variable_position", ".variable_label",
      ".variable_label_original", ".variable_label_prefix", ".category",
      ".count", ".count_se", ".count_per_dep", ".count_per_dep_se",
      ".count_per_indep_group", ".count_per_indep_group_se", ".proportion",
      ".proportion_se", ".mean", ".mean_se", ".median", ".data_label",
      ".comb_categories", ".sum_value", ".id", ".tooltip", ".onclick",
      ".percentage", ".dep_order", ".indep_order", ".category_order"
    )
  )
})

crosstable_columns <- c(
  ".variable_name", ".variable_position", ".variable_label", ".category",
  ".count", ".count_se", ".count_per_dep", ".count_per_dep_se",
  ".count_per_indep_group", ".count_per_indep_group_se", ".proportion",
  ".proportion_se", ".mean", ".mean_se", ".median"
)

test_that("crosstable() gives the columns in their order and records indep", {
  out <- crosstable(ex_survey, dep = c("b_1", "b_2"), indep = "x1_sex")
  expect_identical(names(out), c(crosstable_columns, "x1_sex"))
  expect_identical(attr(out, "saros_indep"), "x1_sex")
  expect_type(out$.count, "integer")
  expect_true(all(is.na(out$.count_se)))
  expect_true(all(is.na(out$.mean_se)))

  none <- crosstable(ex_survey, dep = "b_1")
  expect_identical(names(none), crosstable_columns)
  expect_identical(attr(none, "saros_indep"), character())
})

test_that("a survey summary keeps .count_respondents after .count_se", {
  skip_if_not_installed("srvyr")
  svy <- srvyr::as_survey_design(ex_survey, ids = 1)
  out <- crosstable(svy, dep = "b_1", indep = "x1_sex")
  expect_identical(
    names(out),
    c(append(crosstable_columns, ".count_respondents", after = 6), "x1_sex")
  )
  expect_identical(attr(out, "saros_indep"), "x1_sex")
})

test_that("new_saros_summary() fills, orders and drops columns", {
  x <- data.frame(
    x1_sex = c("Males", "Females"),
    .count = 1:2,
    .variable_name = "b_1",
    .stray = TRUE
  )
  out <- new_saros_summary(x, indep = "x1_sex")
  expect_identical(names(out), c(crosstable_columns, "x1_sex"))
  expect_identical(out$.count, 1:2)
  expect_identical(out$.median, c(NA_real_, NA_real_))
  expect_s3_class(out$.category, "factor")
  expect_identical(attr(out, "saros_indep"), "x1_sex")

  empty <- new_saros_summary(x[0, ], indep = "x1_sex")
  expect_identical(nrow(empty), 0L)
  expect_identical(names(empty), c(crosstable_columns, "x1_sex"))
})

test_that("a new summary column is not taken for an independent variable", {
  out <- crosstable(ex_survey, dep = "b_1", indep = "x1_sex")
  out$.new_statistic <- 1
  expect_identical(get_indep_col_names(out), "x1_sex")
  # Positive control: without the record, it would be.
  attr(out, "saros_indep") <- NULL
  expect_identical(get_indep_col_names(out), c("x1_sex", ".new_statistic"))
})

test_that("get_indep_col_names() falls back when the record no longer fits", {
  out <- crosstable(ex_survey, dep = "b_1", indep = "x1_sex")
  names(out)[names(out) == "x1_sex"] <- "Gender"
  expect_identical(get_indep_col_names(out), "Gender")
  expect_identical(get_indep_col_names(data.frame(.count = 1, g = "a")), "g")
})
