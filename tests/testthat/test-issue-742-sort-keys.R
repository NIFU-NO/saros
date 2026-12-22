# cat_plot_html sorts the groups of `indep` within each facet with keys such
# as "Males___Budapest". The keys were in the column of the variable, so the
# data of the figure, and the CSV that make_link() writes of it for
# download, had them instead of the groups. They are now in a column of
# their own, `.x_sort_key`, and the column of the variable keeps its groups
# (#742).

has_keys_742 <- function(x) any(grepl("___", as.character(x), fixed = TRUE))

test_that("the data of cat_plot_html holds the groups, not the sort keys (#742)", {
  p <- makeme(ex_survey, dep = b_1:b_3, indep = x1_sex)
  expect_false(has_keys_742(p$data$x1_sex))
  expect_setequal(as.character(unique(p$data$x1_sex)), c("Males", "Females"))
  # The keys are in a column of their own
  expect_true(has_keys_742(p$data$.x_sort_key))
  expect_equal(
    sub("___.*$", "", as.character(p$data$.x_sort_key)),
    as.character(p$data$x1_sex)
  )
  # and are not taken for an independent variable
  expect_false(".x_sort_key" %in% get_indep_col_names(p$data))
})

test_that("the figure still shows the groups on the axis and in the tooltips (#742)", {
  p <- makeme(ex_survey, dep = b_1:b_3, indep = x1_sex)
  b <- ggplot2::ggplot_build(p)
  axis <- unlist(lapply(b$layout$panel_params, function(pp) pp$y$get_labels()))
  expect_setequal(unique(axis), c("Males", "Females"))
  expect_false(has_keys_742(b$data[[1]]$tooltip))
  expect_true(all(grepl("Males|Females", b$data[[1]]$tooltip)))
  # The axis is titled by the variable, not by `.x_sort_key`
  skip_if_not(exists("get_labs", asNamespace("ggplot2")))
  expect_equal(ggplot2::get_labs(p)$x, "x1_sex")
})

test_that("the CSV for download holds the groups (#742)", {
  p <- makeme(ex_survey, dep = b_1:b_3, indep = x1_sex)
  folder <- withr::local_tempdir()
  link <- make_link(p$data, folder = folder, file_prefix = "fig742")
  file <- list.files(folder, pattern = "\\.csv$", full.names = TRUE)
  expect_length(file, 1)
  csv <- utils::read.csv(file)
  expect_false(has_keys_742(csv$x1_sex))
  expect_setequal(unique(csv$x1_sex), c("Males", "Females"))
})

test_that("the survey cycles keep their years in the data (#742)", {
  lv <- c("Low", "Mid", "High")
  d <- data.frame(
    year = rep(c(2024, 2025), each = 6),
    q1 = factor(rep(lv, 4), lv),
    q2 = factor(rep(rev(lv), 4), lv)
  )
  attr(d$q1, "label") <- "Question - q1"
  attr(d$q2, "label") <- "Question - q2"
  p <- makeme(
    d,
    dep = c(q1, q2),
    cycle_var = "year",
    cycle_current = 2025,
    cycle_previous = 2024
  )
  expect_false(has_keys_742(p$data$year))
})
