# key_figures(): the key figures of one mesos group, from one table with the
# figures of all groups (#796).

figures <- data.frame(
  mesos_var = "f_uni",
  mesos_group = c("A", "A", "A", "B", "B", NA, NA, NA),
  title = c(rep("Uni of A", 3), "Uni of B", "Uni of B", rep("The country", 3)),
  label = c("Students", "Invited", "Rate", "Invited", "Rate", "Invited", "Rate", "Groups"),
  value = c("300", "120", "45 %", "80", "61 %", "200", "51 %", "2")
)
table_of <- function(...) {
  data.frame(..., check.names = FALSE, stringsAsFactors = FALSE)
}

testthat::test_that("the group's figures are in a column headed by its title", {
  testthat::expect_identical(
    key_figures(figures, mesos_var = "f_uni", mesos_group = "A"),
    table_of(
      `Key figure` = c("Students", "Invited", "Rate"),
      `Uni of A` = c("300", "120", "45 %")
    )
  )
})

testthat::test_that("total = TRUE adds the total, with empty cells", {
  testthat::expect_identical(
    key_figures(figures, mesos_var = "f_uni", mesos_group = "A", total = TRUE),
    table_of(
      `Key figure` = c("Students", "Invited", "Rate", "Groups"),
      `Uni of A` = c("300", "120", "45 %", ""),
      All = c("", "200", "51 %", "2")
    )
  )
})

testthat::test_that("the rows come in the order of the data", {
  out <- key_figures(figures[8:1, ], "f_uni", "A", total = TRUE)
  testthat::expect_identical(
    out[[1]],
    c("Groups", "Rate", "Invited", "Students")
  )
  testthat::expect_identical(out[["All"]], c("2", "51 %", "200", ""))
})

testthat::test_that("without a group, the total is alone", {
  national <- table_of(
    `Key figure` = c("Invited", "Rate", "Groups"),
    All = c("200", "51 %", "2")
  )
  testthat::expect_identical(key_figures(figures), national)
  testthat::expect_identical(key_figures(figures, total = TRUE), national)
  testthat::expect_identical(key_figures(figures, mesos_var = "f_uni"), national)
})

testthat::test_that("a group or total of another mesos variable is not used", {
  other <- transform(figures, mesos_var = "region", value = "wrong")
  both <- rbind(other, figures)
  testthat::expect_identical(
    key_figures(both, "f_uni", "A", total = TRUE),
    key_figures(figures, "f_uni", "A", total = TRUE)
  )
  # Without `mesos_var` there is no telling which of the totals is meant
  testthat::expect_error(key_figures(both), "different values.*Invited")
  # A total for every mesos variable
  shared <- figures
  shared$mesos_var[is.na(shared$mesos_group)] <- NA
  testthat::expect_identical(
    key_figures(shared, "f_uni", "A", total = TRUE),
    key_figures(figures, "f_uni", "A", total = TRUE)
  )
})

testthat::test_that("a group without figures gives a warning and one cell for the reader", {
  one_cell <- table_of(C = "There are no key figures to show.")
  testthat::expect_warning(
    out <- key_figures(figures, "f_uni", "C", total = TRUE),
    "no key figures for \"C\" of `f_uni`"
  )
  testthat::expect_identical(out, one_cell)

  # Rows without a value are no figures either
  empty <- transform(figures[1:2, ], value = NA)
  testthat::expect_warning(out <- key_figures(empty, "f_uni", "A"), "\"A\"")
  testthat::expect_identical(dim(out), c(1L, 1L))
  testthat::expect_named(out, "Uni of A")

  testthat::expect_warning(
    out <- key_figures(figures[1:5, ]),
    "no key figures for the total"
  )
  testthat::expect_named(out, "All")
  testthat::expect_warning(key_figures(figures[0, ], "f_uni", "A"), "\"A\"")
})

testthat::test_that("the texts are the settings in effect", {
  # The language also sets the texts of other functions, such as make_link()
  withr::local_options(saros = getOption("saros"))
  global_settings_set_language("nb", quiet = TRUE)
  testthat::expect_named(
    key_figures(figures, "f_uni", "A", total = TRUE),
    c("N\u00f8kkeltall", "Uni of A", "Alle")
  )
  testthat::expect_warning(out <- key_figures(figures, "f_uni", "C"))
  testthat::expect_identical(
    out[[1]],
    "Det finnes ingen n\u00f8kkeltall \u00e5 vise."
  )
  global_settings_set(
    list(translations = list(crowd_all = "Hele landet")),
    quiet = TRUE
  )
  testthat::expect_named(key_figures(figures)[2], "Hele landet")
  # Also when no settings are stored (#689)
  withr::local_options(saros = NULL)
  testthat::expect_named(key_figures(figures), c("Key figure", "All"))
})

testthat::test_that("numbers and factors are shown as text, and headings differ", {
  read <- data.frame(
    mesos_var = factor("school"),
    mesos_group = c(101L, NA),
    title = NA,
    label = factor("Invited"),
    value = c(12, 34.5)
  )
  testthat::expect_identical(
    key_figures(read, "school", "101", total = TRUE),
    table_of(`Key figure` = "Invited", `101` = "12", All = "34.5")
  )
  same <- transform(figures, title = "All")
  out <- key_figures(same, "f_uni", "A", total = TRUE)
  testthat::expect_identical(anyDuplicated(names(out)), 0L)
})

testthat::test_that("wrong input stops with an error that names it", {
  testthat::expect_error(
    key_figures(figures[c("mesos_var", "title", "value")]),
    "lacks the columns `mesos_group` and `label`"
  )
  testthat::expect_error(key_figures("x"), "data.*must be a data frame")
  testthat::expect_error(key_figures(figures, "f_uni", 1), "mesos_group.*must be a string")
  testthat::expect_error(key_figures(figures, total = NA), "total.*must be")
  testthat::expect_error(key_figures(figures, mesos_group = "A"), "mesos_var.*is needed")
  twice <- rbind(figures, transform(figures[2, ], value = "999"))
  err <- testthat::expect_error(
    key_figures(twice, "f_uni", "A"),
    "different values.*Invited"
  )
  testthat::expect_identical(as.character(err$call[[1]]), "key_figures")
  # The same row twice does no harm
  testthat::expect_identical(
    key_figures(rbind(figures, figures[2, ]), "f_uni", "A"),
    key_figures(figures, "f_uni", "A")
  )
})
