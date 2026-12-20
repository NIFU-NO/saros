# makeme(side_columns = ) (#657): columns of numbers beside the bars of
# cat_plot_html, such as the mean, the share of "Don't know" and the mean of
# another crowd.

answer_levels <- c("Low", "Mid", "High", "Don't know")

answers <- function(...) {
  counts <- c(...)
  factor(rep(names(counts), counts), levels = answer_levels)
}

# Unit A, 12 respondents, and unit B, 10. The mean is over the codes of Low
# (1), Mid (2) and High (3); "Don't know" and NA are left out of it.
# q1: A 2 Low, 3 Mid, 3 High, 2 Don't know, 2 NA: mean 17/8, share 2/10
#     B 8 High, 2 Don't know: mean 3, share 2/10
#     all: mean 41/16
# q2: A 5 Low, 5 Mid, 2 Don't know: mean 1.5, share 2/12
#     B 1 Low, 9 High: mean 2.8, share 0
#     all: mean 43/20
two_units <- function() {
  data <- data.frame(
    unit = rep(c("A", "B"), c(12, 10)),
    q1 = c(
      answers(Low = 2, Mid = 3, High = 3, "Don't know" = 2),
      factor(c(NA, NA), levels = answer_levels),
      answers(High = 8, "Don't know" = 2)
    ),
    q2 = c(
      answers(Low = 5, Mid = 5, "Don't know" = 2),
      answers(Low = 1, High = 9)
    )
  )
  attr(data$q1, "label") <- "Question - First"
  attr(data$q2, "label") <- "Question - Second"
  data
}

side_plot <- function(
  data = two_units(),
  ...,
  side_columns = "mean",
  hide_for_crowd_if_category_k_below = 0
) {
  makeme(
    data = data,
    dep = tidyselect::all_of(c("q1", "q2")),
    side_columns = side_columns,
    categories_treated_as_na = "Don't know",
    hide_for_crowd_if_category_k_below = hide_for_crowd_if_category_k_below,
    ...
  )
}

unit_a <- function(...) {
  side_plot(..., mesos_var = "unit", mesos_group = "A")
}

# The value of a side column for each question, in the order q1, q2
side_values <- function(p, column) {
  rows <- unique(p$data[, c(".variable_name", column)])
  rows[[column]][match(c("q1", "q2"), rows$.variable_name)]
}

side_headings <- function(p) {
  p$scales$get_scales("y")$secondary.axis$labels
}

testthat::test_that("mean and share_na are worked out over the valid answers", {
  p <- unit_a(crowd = "target", side_columns = c("mean", "share_na"))
  testthat::expect_s3_class(p, "ggplot")
  testthat::expect_equal(side_values(p, ".side_mean"), c(17 / 8, 1.5))
  testthat::expect_equal(side_values(p, ".side_share_na"), c(2 / 10, 2 / 12))
  testthat::expect_equal(
    side_headings(p),
    c("Mean", "Don't know\n(%)")
  )
})

testthat::test_that("mean_<crowd> shows the mean of another crowd", {
  p <- unit_a(
    crowd = "target",
    side_columns = c("mean", "mean_all", "mean_others")
  )
  testthat::expect_equal(side_values(p, ".side_mean"), c(17 / 8, 1.5))
  testthat::expect_equal(side_values(p, ".side_mean_all"), c(41 / 16, 43 / 20))
  testthat::expect_equal(side_values(p, ".side_mean_others"), c(3, 2.8))
  testthat::expect_equal(
    side_headings(p),
    c("Mean", "Mean, All", "Mean,\nOthers")
  )
  # Each crowd asked for has the same columns
  out <- unit_a(
    crowd = c("target", "others"),
    side_columns = c("mean", "mean_all")
  )
  testthat::expect_equal(side_values(out[[2]], ".side_mean"), c(3, 2.8))
  testthat::expect_equal(
    side_values(out[[2]], ".side_mean_all"),
    c(41 / 16, 43 / 20)
  )
})

testthat::test_that("a question hidden for the crowd compared with has no mean", {
  # In unit B, q1 has a single category apart from "Don't know", which the
  # default hide_for_crowd_if_category_k_below = 2 hides
  p <- unit_a(
    crowd = "target",
    side_columns = c("mean", "mean_others"),
    hide_for_crowd_if_category_k_below = 2
  )
  testthat::expect_equal(side_values(p, ".side_mean"), c(17 / 8, 1.5))
  testthat::expect_equal(side_values(p, ".side_mean_others"), c(NA, 2.8))
  # The cell is empty in the figure
  text_layer <- p$layers[[length(p$layers)]]
  labels <- text_layer$data$.side_label[text_layer$data$.side_y ==
    max(text_layer$data$.side_y)]
  testthat::expect_setequal(labels, c("", "2.8"))
})

testthat::test_that("the side columns are drawn beside the bars, under their headings", {
  p <- unit_a(crowd = "target", side_columns = c("mean", "share_na"))
  text_layer <- p$layers[[length(p$layers)]]
  testthat::expect_s3_class(text_layer$geom, "GeomText")
  positions <- sort(unique(text_layer$data$.side_y))
  testthat::expect_length(positions, 2)
  # To the right of the bars, which end at 100 %
  testthat::expect_true(all(positions > 1))
  y_scale <- p$scales$get_scales("y")
  testthat::expect_equal(y_scale$secondary.axis$breaks, positions)
  # The axis of the bars stops at 100 %
  testthat::expect_equal(y_scale$breaks, seq(0, 1, by = .25))
  testthat::expect_gt(y_scale$limits[2], max(positions))
  # One label per question and column: the mean with one decimal, the share
  # in percent
  testthat::expect_setequal(
    text_layer$data$.side_label,
    c("2.1", "1.5", "20", "17")
  )
})

testthat::test_that("the decimal symbol is used in the side columns", {
  p <- unit_a(crowd = "target", data_label_decimal_symbol = ",")
  text_layer <- p$layers[[length(p$layers)]]
  testthat::expect_setequal(text_layer$data$.side_label, c("2,1", "1,5"))
})

testthat::test_that("mean_parent is the mean of the rest of the parent unit", {
  data <- two_units()
  data$region <- "North"
  p <- unit_a(
    data,
    crowd = "target",
    side_columns = "mean_parent",
    mesos_parent_var = "region"
  )
  # Unit B is the rest of the North
  testthat::expect_equal(side_values(p, ".side_mean_parent"), c(3, 2.8))
  testthat::expect_equal(side_headings(p), "Mean,\nParent")
  testthat::expect_error(
    unit_a(crowd = "target", side_columns = "mean_parent"),
    "mesos_parent_var"
  )
})

testthat::test_that("the crowds compared with need not be among those shown", {
  p <- unit_a(crowd = "all", side_columns = "mean_target")
  testthat::expect_s3_class(p, "ggplot")
  testthat::expect_equal(side_values(p, ".side_mean_target"), c(17 / 8, 1.5))
})

testthat::test_that("the side columns follow the groups of indep", {
  data <- two_units()
  data$sex <- factor(rep(c("Male", "Female"), 11))
  p <- side_plot(data, indep = "sex", side_columns = c("mean", "share_na"))
  rows <- unique(p$data[, c(".variable_name", ".side_mean", ".side_share_na")])
  testthat::expect_equal(nrow(rows), 4)
  sex <- as.character(stringi::stri_replace_all_regex(
    p$data$sex,
    "___.+$",
    ""
  ))
  for (q in c("q1", "q2")) {
    for (s in c("Male", "Female")) {
      x <- data[[q]][data$sex == s]
      valid <- !is.na(x) & x != "Don't know"
      in_cell <- p$data$.variable_name == q & sex == s
      testthat::expect_equal(
        unique(p$data$.side_mean[in_cell]),
        mean(as.integer(x[valid]))
      )
      testthat::expect_equal(
        unique(p$data$.side_share_na[in_cell]),
        sum(x == "Don't know", na.rm = TRUE) / sum(!is.na(x))
      )
    }
  }
})

testthat::test_that("the groups are matched without the (N = ...) of add_n_to_indep_label", {
  data <- two_units()
  data$sex <- factor(rep(c("Male", "Female"), 11))
  p <- side_plot(
    data,
    indep = "sex",
    side_columns = c("mean", "mean_all"),
    crowd = "target",
    mesos_var = "unit",
    mesos_group = "A",
    add_n_to_indep_label = TRUE
  )
  testthat::expect_false(anyNA(p$data$.side_mean))
  testthat::expect_false(anyNA(p$data$.side_mean_all))
  testthat::expect_true(any(grepl("(N = ", p$data$sex, fixed = TRUE)))
})

testthat::test_that("survey data are weighted", {
  data <- data.frame(
    q1 = factor(
      c("Low", "High", "Don't know", "Low", NA, "Mid"),
      levels = answer_levels
    ),
    q2 = factor(
      c("Low", "Mid", "Mid", "High", "High", "Low"),
      levels = answer_levels
    ),
    w = c(1, 3, 2, 1, 4, 2)
  )
  design <- srvyr::as_survey_design(data, weights = w)
  p <- side_plot(design, side_columns = c("mean", "share_na"))
  # q1: (1 * 1 + 3 * 3 + 1 * 1 + 2 * 2) / (1 + 3 + 1 + 2), and 2 of 9
  # q2: (1 * 1 + 2 * 3 + 2 * 2 + 3 * 1 + 3 * 4 + 1 * 2) / 13
  testthat::expect_equal(side_values(p, ".side_mean"), c(15 / 7, 28 / 13))
  testthat::expect_equal(side_values(p, ".side_share_na"), c(2 / 9, 0))
})

testthat::test_that("the headings are in translations", {
  p <- unit_a(
    crowd = "target",
    side_columns = c("mean", "mean_others"),
    translations = list(
      side_heading_mean = "Average",
      side_heading_mean_crowd = "Avg %s",
      crowd_others = "rest"
    )
  )
  testthat::expect_equal(side_headings(p), c("Average", "Avg rest"))
  global_settings_set_language("nb", quiet = TRUE)
  withr::defer(global_settings_set_language("en", quiet = TRUE))
  p <- unit_a(crowd = "target", side_columns = c("mean", "share_na", "mean_all"))
  testthat::expect_equal(
    side_headings(p),
    c("Snitt", "Vet ikke\n(%)", "Snitt,\nAlle")
  )
})

testthat::test_that("the headings add to the height of the figure", {
  with_side <- unit_a(crowd = "target", side_columns = c("mean", "mean_others"))
  without <- unit_a(crowd = "target", side_columns = NULL)
  testthat::expect_equal(attr(with_side$data, "side_heading_lines"), 2)
  testthat::expect_null(attr(without$data, "side_heading_lines"))
  testthat::expect_gt(
    fig_height_h_barchart2(with_side, min = 0),
    fig_height_h_barchart2(without, min = 0)
  )
})

testthat::test_that("a single question, its label hidden, has its side column", {
  p <- makeme(
    data = two_units(),
    dep = tidyselect::all_of("q2"),
    side_columns = "mean",
    categories_treated_as_na = "Don't know"
  )
  testthat::expect_equal(unique(p$data$.side_mean), 43 / 20)
})

testthat::test_that("side_columns are checked", {
  testthat::expect_error(
    unit_a(crowd = "target", side_columns = "median"),
    "side_columns"
  )
  testthat::expect_error(
    unit_a(crowd = "target", side_columns = c("mean", "mean")),
    "side_columns"
  )
  testthat::expect_error(
    unit_a(crowd = "target", type = "cat_table_html"),
    "cat_plot_html"
  )
  testthat::expect_error(
    unit_a(crowd = "target", vertical = TRUE),
    "vertical = FALSE"
  )
  testthat::expect_error(
    makeme(
      data = two_units(),
      dep = tidyselect::all_of(c("q1", "q2")),
      side_columns = "share_na"
    ),
    "categories_treated_as_na"
  )
  # A crowd compared with needs mesos_var and mesos_group, as in crowd
  testthat::expect_error(
    side_plot(side_columns = "mean_others"),
    "side_columns"
  )
})

testthat::test_that("the side columns are left out of the independent variables", {
  p <- side_plot(side_columns = c("mean", "share_na"))
  testthat::expect_length(get_indep_col_names(p$data), 0)
})
