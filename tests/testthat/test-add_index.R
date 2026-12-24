# add_index(): the average of related questions as a variable, index_note():
# its description, and `interval_label` of makeme().

likert <- c("Low", "Mid", "High")
answers <- data.frame(
  q1 = factor(c("Low", "High", NA, "Don't know", NA), c(likert, "Don't know")),
  q2 = factor(c("High", "High", "Mid", NA, NA), c(likert, "Don't know")),
  q3 = factor(c("Low", "Mid", NA, "High", NA), c(likert, "Don't know")),
  n1 = c(1, 2, 3, 4, NA),
  n2 = c(3L, 4L, 5L, NA, NA),
  txt = "a"
)
for (v in names(answers)) attr(answers[[v]], "label") <- paste("Theme -", v)
index <- function(...) as.numeric(add_index(answers, ...)[[".index"]])

testthat::test_that("the index is the average of the questions answered", {
  dk <- "Don't know"
  # Row 3 and 4 have answered one of three, fewer than half
  testthat::expect_equal(
    index(q1:q3, categories_treated_as_na = dk),
    c(5 / 3, 8 / 3, NA, NA, NA)
  )
  testthat::expect_equal(
    index(q1:q3, categories_treated_as_na = dk, min_answered = 0),
    c(5 / 3, 8 / 3, 2, 3, NA)
  )
  testthat::expect_equal(index(q1:q3, categories_treated_as_na = dk, min_answered = 1), c(5 / 3, 8 / 3, NA, NA, NA))
  testthat::expect_equal(index(n1:n2), c(2, 3, 4, 4, NA))
})

testthat::test_that("the average over respondents is the theme score", {
  items <- paste0("p_", 1:4)
  with_index <- add_index(ex_survey, tidyselect::all_of(items))
  score <- makeme(
    ex_survey,
    type = "theme_table_html",
    themes = data.frame(theme = "P", variable = items),
    digits = 6
  )
  testthat::expect_equal(round(mean(with_index$.index, na.rm = TRUE), 6), score$Mean)
  testthat::expect_identical(sum(!is.na(with_index$.index)), score$N)
})

testthat::test_that("reverse turns the scale around, without the categories that are no answers", {
  testthat::expect_equal(
    index(q1:q3, reverse = q2, categories_treated_as_na = "Don't know"),
    c(1, 2, NA, NA, NA)
  )
  testthat::expect_error(index(q1, reverse = q2), "among.*q2")
  testthat::expect_error(index(n1:n2, reverse = n1), "only for factors")
})

testthat::test_that("categories_treated_as_na follows the setting of makeme()", {
  withr::local_options(saros = getOption("saros"))
  testthat::expect_equal(index(q1:q3)[4], 3.5)
  global_settings_set(list(categories_treated_as_na = "Don't know"), quiet = TRUE)
  testthat::expect_equal(index(q1:q3)[4], NA_real_)
})

testthat::test_that("the label is the shared part of the labels, or the one given", {
  label <- function(...) attr(add_index(answers, ...)[[".index"]], "label")
  testthat::expect_identical(label(q1:q3), "Theme")
  testthat::expect_identical(label(q1:q3, label = "My index"), "My index")
  out <- add_index(answers, q1:q3, name = "ix")
  testthat::expect_named(out, c(names(answers), "ix"))
  testthat::expect_identical(out[names(answers)], answers)
})

testthat::test_that("questions that cannot be averaged stop with an error", {
  other <- transform(answers, q3 = factor(q3, rev(levels(q3))))
  testthat::expect_error(add_index(other, q1:q3), "same scale")
  testthat::expect_error(index(c(q1, n1)), "same scale")
  testthat::expect_error(index(c(q1, txt)), "factors or numbers.*txt")
  testthat::expect_error(index(tidyselect::starts_with("zzz")), "no questions")
  testthat::expect_error(add_index("x", q1), "data.*must be a data frame")
  testthat::expect_error(index(q1, min_answered = 2), "min_answered")
})

testthat::test_that("index_note() describes the index in the language of the settings", {
  withr::local_options(saros = getOption("saros"))
  factors <- add_index(answers, q1:q3, categories_treated_as_na = "Don't know")
  numbers <- add_index(answers, n1:n2, name = "ix")
  testthat::expect_identical(index_note(factors), "Average of 3 questions, from 1 (Low) to 3 (High).")
  testthat::expect_identical(index_note(numbers, "ix"), "Average of 2 questions.")
  testthat::expect_error(index_note(answers), "no index")
  global_settings_set_language("nb", quiet = TRUE)
  testthat::expect_identical(
    index_note(factors),
    "Gjennomsnitt av 3 sp\u00f8rsm\u00e5l, fra 1 (Low) til 3 (High)."
  )
})

testthat::test_that("a survey design gets the index among its variables", {
  testthat::skip_if_not_installed("srvyr")
  design <- srvyr::as_survey_design(ex_survey)
  testthat::expect_identical(
    add_index(design, p_1:p_4)$variables$.index,
    add_index(ex_survey, p_1:p_4)$.index
  )
})

testthat::test_that("interval_label = 'mean' puts the mean on the box plots", {
  data <- add_index(ex_survey, b_1:b_3)
  labels <- function(...) {
    p <- makeme(data, dep = .index, indep = x3_nationality, type = "int_plot_html", ...)
    as.data.frame(p$layers[[length(p$layers)]]$data)
  }
  testthat::expect_identical(labels(), labels(interval_label = "median"))
  # The groups differ in the mean, and hardly in the median
  testthat::expect_true(all(startsWith(labels()$.label, "Median: ")))
  mean <- labels(interval_label = "mean")
  testthat::expect_identical(mean$.label, sprintf("Mean: %.2f", mean$mean))
  testthat::expect_equal(mean$.label_y, mean$mean)
  testthat::expect_gt(length(unique(mean$.label)), length(unique(labels()$.label)))
  # The box and the violin stay
  testthat::expect_identical(
    length(makeme(data, dep = .index, type = "int_plot_html", interval_label = "mean")$layers),
    length(makeme(data, dep = .index, type = "int_plot_html")$layers)
  )
  testthat::expect_error(labels(interval_label = "mode"), "interval_label")
})

testthat::test_that("no axis is titled by an internal column", {
  titles <- function(...) {
    p <- makeme(ex_survey, type = "int_plot_html", ...)
    unlist(ggplot2::ggplot_build(p)$plot$labels[c("x", "y")])
  }
  label <- attr(ex_survey$c_1, "label")
  testthat::expect_identical(unname(titles(dep = c_1)), label)
  testthat::expect_null(titles(dep = c_1:c_2))
  testthat::expect_identical(unname(titles(dep = c_1, indep = x1_sex)), c("Gender", label))
  testthat::expect_identical(unname(titles(dep = c_1:c_2, indep = x1_sex)), "Gender")
})
