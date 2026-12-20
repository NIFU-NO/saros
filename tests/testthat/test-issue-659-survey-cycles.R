# makeme(cycle_var = , cycle_current = , cycle_previous = ,
# cycle_comparable = , cycle_display = ) (#659): the current survey cycle
# next to the previous one, for the questions that can be compared, with
# the hide rules applied to each cycle.

answer_levels <- c("Low", "Mid", "High")

# `n` rows of one unit in one cycle. Of each question, the first `answered`
# rows have answers, Low, Mid and High in turn, and the rest are NA.
block <- function(unit, year, n = 6, q1 = n, q2 = n, q3 = n) {
  answers <- function(k) {
    factor(
      c(rep(answer_levels, length.out = k), rep(NA, n - k)),
      levels = answer_levels
    )
  }
  data.frame(
    unit = rep(unit, n),
    year = rep(year, n),
    q1 = answers(q1),
    q2 = answers(q2),
    q3 = answers(q3)
  )
}

# With hide_for_crowd_if_valid_n_below = 5, in unit A q1 has too few
# answers in 2024, the previous cycle, and q3 too few in 2025, the current.
# Both cycles together have enough, which is how they were counted before.
# 2023 is a cycle not asked for.
two_cycles <- function() {
  data <- rbind(
    block("A", 2025, q3 = 3),
    block("A", 2024, q1 = 3),
    block("B", 2025),
    block("B", 2024),
    block("B", 2023)
  )
  for (q in c("q1", "q2", "q3")) {
    attr(data[[q]], "label") <- paste0("Question - ", q)
  }
  data
}

cycle_output <- function(
  data = two_cycles(),
  ...,
  type = "cat_plot_html",
  hide_for_crowd_if_valid_n_below = 5
) {
  makeme(
    data = data,
    dep = tidyselect::all_of(c("q1", "q2", "q3")),
    cycle_var = "year",
    cycle_current = 2025,
    cycle_previous = 2024,
    type = type,
    hide_for_crowd_if_valid_n_below = hide_for_crowd_if_valid_n_below,
    ...
  )
}

unit_a <- function(...) {
  cycle_output(..., mesos_var = "unit", mesos_group = "A")
}

# The cycles shown for each question, as "q1 2025" and so on
shown <- function(x) {
  data <- if (inherits(x, "ggplot")) x$data else x
  year <- sub("___.*$", "", as.character(data$year))
  sort(unique(paste(data$.variable_name, year)))
}

testthat::test_that("the hide rules are applied to each cycle on its own", {
  out <- unit_a(crowd = c("target", "others", "all"))
  # The target: q1 is too small in the previous cycle, so only its current
  # cycle is shown; q3 is too small in the current cycle, so it is hidden
  testthat::expect_equal(shown(out$Target), c("q1 2025", "q2 2024", "q2 2025"))
  # The others follow the target, in each cycle
  testthat::expect_equal(shown(out$Others), c("q1 2025", "q2 2024", "q2 2025"))
  # All the units have enough answers in both cycles
  testthat::expect_equal(
    shown(out$All),
    c("q1 2024", "q1 2025", "q2 2024", "q2 2025", "q3 2024", "q3 2025")
  )
})

testthat::test_that("only the questions in cycle_comparable show the previous cycle", {
  out <- cycle_output(cycle_comparable = c("q1", "q3"))
  testthat::expect_equal(
    shown(out),
    c("q1 2024", "q1 2025", "q2 2025", "q3 2024", "q3 2025")
  )
})

testthat::test_that("the rows of other cycles are left out", {
  out <- cycle_output()
  testthat::expect_setequal(
    unique(sub("___.*$", "", as.character(out$data$year))),
    c("2024", "2025")
  )
  # Unit B in 2025: 2 of 6 answered Low
  data <- two_cycles()
  in_2025 <- data$year == 2025
  low <- out$data[
    out$data$.variable_name == "q2" &
      startsWith(as.character(out$data$year), "2025") &
      out$data$.category == "Low",
  ]
  testthat::expect_equal(
    low$.proportion,
    mean(data$q2[in_2025] == "Low", na.rm = TRUE)
  )
})

testthat::test_that("the current cycle is on top, as bars or as panels", {
  bars <- cycle_output()
  built <- ggplot2::ggplot_build(bars)
  labels <- built$layout$panel_params[[1]]$y$get_labels()
  # From the bottom up
  testthat::expect_equal(labels, c("2024", "2025"))

  panels <- cycle_output(cycle_display = "panel")
  testthat::expect_true("year" %in% names(panels$facet$params$rows))
  built <- ggplot2::ggplot_build(panels)
  first_panel <- built$layout$layout[built$layout$layout$ROW == 1, ]
  testthat::expect_equal(as.character(first_panel$year), "2025")
})

testthat::test_that("a table has the current cycle first", {
  out <- cycle_output(type = "cat_table_html")
  testthat::expect_equal(
    as.character(out$year),
    rep(c("2025", "2024"), 3)
  )
})

testthat::test_that("the cycles work with survey data", {
  data <- two_cycles()
  data$w <- ifelse(data$unit == "A", 2, 1)
  design <- srvyr::as_survey_design(data, weights = w)
  out <- cycle_output(
    design,
    crowd = c("target", "all"),
    mesos_var = "unit",
    mesos_group = "A"
  )
  testthat::expect_equal(shown(out$Target), c("q1 2025", "q2 2024", "q2 2025"))
  testthat::expect_length(shown(out$All), 6)
})

# One unit. q1: in 2025 4 High and 2 Low, mean 14/6; in 2024 2 High and
# 4 Low, mean 10/6. q2 is the same in both cycles.
change_data <- function() {
  data <- data.frame(
    year = rep(c(2025, 2024), each = 6),
    q1 = factor(
      c(rep("High", 4), rep("Low", 2), rep("High", 2), rep("Low", 4)),
      levels = answer_levels
    ),
    q2 = factor(rep(c("Low", "Mid", "High"), 4), levels = answer_levels)
  )
  attr(data$q1, "label") <- "Question - q1"
  attr(data$q2, "label") <- "Question - q2"
  data
}

change_plot <- function(...) {
  makeme(
    data = change_data(),
    dep = tidyselect::all_of(c("q1", "q2")),
    cycle_var = "year",
    cycle_current = 2025,
    cycle_previous = 2024,
    ...
  )
}

# The value of a side column for each question and cycle
side_value <- function(p, column, question, year) {
  rows <- p$data$.variable_name == question &
    startsWith(as.character(p$data$year), year)
  unique(p$data[[column]][rows])
}

testthat::test_that("change is the change in the mean, on the current cycle", {
  p <- change_plot(side_columns = c("mean", "change"))
  testthat::expect_equal(side_value(p, ".side_change", "q1", "2025"), 4 / 6)
  testthat::expect_equal(side_value(p, ".side_change", "q1", "2024"), NA_real_)
  testthat::expect_equal(side_value(p, ".side_change", "q2", "2025"), 0)
  text_layer <- p$layers[[length(p$layers)]]$data
  testthat::expect_setequal(
    text_layer$.side_label[text_layer$.side_y == max(text_layer$.side_y)],
    c("+0.7", "", "0.0", "")
  )
})

testthat::test_that("change_pp is the change in the share of the categories of sort_dep_by", {
  for (sort_dep_by in list("High", ".upper")) {
    p <- change_plot(side_columns = "change_pp", sort_dep_by = sort_dep_by)
    # 4 of 6 against 2 of 6 chose High
    testthat::expect_equal(
      side_value(p, ".side_change_pp", "q1", "2025"),
      100 / 3
    )
  }
  text_layer <- p$layers[[length(p$layers)]]$data
  testthat::expect_true("+33" %in% text_layer$.side_label)
})

testthat::test_that("a question not compared has no change", {
  p <- change_plot(
    side_columns = c("change", "change_pp"),
    sort_dep_by = "High",
    cycle_comparable = "q1"
  )
  testthat::expect_equal(side_value(p, ".side_change", "q2", "2025"), NA_real_)
  testthat::expect_equal(side_value(p, ".side_change_pp", "q2", "2025"), NA_real_)
  testthat::expect_equal(shown(p), c("q1 2024", "q1 2025", "q2 2025"))
})

testthat::test_that("the headings of the change are in translations", {
  p <- change_plot(side_columns = c("change", "change_pp"), sort_dep_by = "High")
  headings <- p$scales$get_scales("y")$secondary.axis$labels
  testthat::expect_equal(headings, c("Change", "Change\n(pp)"))
  global_settings_set_language("nb", quiet = TRUE)
  withr::defer(global_settings_set_language("en", quiet = TRUE))
  p <- change_plot(side_columns = c("change", "change_pp"), sort_dep_by = "High")
  headings <- p$scales$get_scales("y")$secondary.axis$labels
  testthat::expect_equal(headings, c("Endring", "Endring\n(%-poeng)"))
})

testthat::test_that("dep_first_n ranks the questions by the current cycle", {
  # The share of High: q1 4/6 in 2025 and 2/6 in 2024, q2 3/6 and 5/6. q1
  # leads in 2025, q2 over both cycles.
  data <- change_data()
  data$q2 <- factor(
    c(rep("High", 3), rep("Low", 3), rep("High", 5), "Low"),
    levels = answer_levels
  )
  attr(data$q2, "label") <- "Question - q2"
  out <- makeme(
    data = data,
    dep = tidyselect::all_of(c("q1", "q2")),
    cycle_var = "year",
    cycle_current = 2025,
    cycle_previous = 2024,
    sort_dep_by = "High",
    dep_first_n = 1
  )
  testthat::expect_equal(unique(as.character(out$data$.variable_name)), "q1")
  # Both cycles of it are shown
  testthat::expect_equal(shown(out), c("q1 2024", "q1 2025"))
})

testthat::test_that("the arguments of the cycles are checked", {
  testthat::expect_error(
    cycle_output(indep = "unit"),
    "cannot be combined with"
  )
  testthat::expect_error(
    makeme(
      data = two_cycles(),
      dep = tidyselect::all_of("q1"),
      cycle_var = "year",
      cycle_current = 2025
    ),
    "cycle_previous"
  )
  testthat::expect_error(
    makeme(
      data = two_cycles(),
      dep = tidyselect::all_of("q1"),
      cycle_var = "year",
      cycle_current = 2026,
      cycle_previous = 2025
    ),
    "2026"
  )
  testthat::expect_error(
    makeme(
      data = two_cycles(),
      dep = tidyselect::all_of("q1"),
      cycle_var = "year",
      cycle_current = 2025,
      cycle_previous = 2025
    ),
    "must differ"
  )
  testthat::expect_error(
    makeme(
      data = two_cycles(),
      dep = tidyselect::all_of("q1"),
      cycle_var = "cycle",
      cycle_current = 2025,
      cycle_previous = 2024
    ),
    "cycle_var"
  )
  testthat::expect_error(
    cycle_output(cycle_comparable = c("q1", "q9")),
    "q9"
  )
  testthat::expect_error(
    cycle_output(type = "int_table_html"),
    "cycle_var"
  )
  testthat::expect_error(
    cycle_output(cycle_display = "side"),
    "cycle_display"
  )
  testthat::expect_error(
    makeme(
      data = two_cycles(),
      dep = tidyselect::all_of("q1"),
      cycle_current = 2025,
      cycle_previous = 2024
    ),
    "cycle_var"
  )
  testthat::expect_error(
    makeme(
      data = change_data(),
      dep = tidyselect::all_of("q1"),
      side_columns = "change"
    ),
    "cycle_var"
  )
  testthat::expect_error(
    change_plot(side_columns = "change_pp"),
    "sort_dep_by"
  )
})
