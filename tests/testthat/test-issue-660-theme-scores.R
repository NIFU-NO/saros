# makeme(type = "theme_table_html" / "theme_plot_html") (#660): one score for
# each theme, scored for each respondent first.

lik <- function(...) {
  factor(c(...), levels = c("Low", "Mid", "High", "Don't know"))
}

# Level codes Low 1, Mid 2, High 3; "Don't know" is not a valid answer.
# Unit A is rows 1-4, unit B rows 5-8.
answers <- data.frame(
  unit = rep(c("A", "B"), each = 4),
  q1 = lik("Low", "Mid", "High", "High", "Low", "Low", "Mid", NA),
  q2 = lik("Mid", "Mid", "Don't know", NA, "High", "High", "High", "Low"),
  q3 = lik("High", NA, NA, NA, "Mid", "Mid", "Low", "High"),
  w = rep(c(1, 2), each = 4)
)
for (v in c("q1", "q2", "q3")) {
  attr(answers[[v]], "label") <- paste0("Question - ", v)
}

# Not named theme_set, which makeme() could mistake for ggplot2's (#697)
theme_rows <- data.frame(
  theme = c("T1", "T1", "T2"),
  variable = c("q1", "q2", "q3")
)

# The rule on the number of categories used is off: with four respondents
# in a unit, it would hide most questions
theme_table <- function(
  ...,
  data = answers,
  themes = theme_rows,
  hide_for_crowd_if_category_k_below = 0
) {
  makeme(
    data = data,
    type = "theme_table_html",
    themes = themes,
    categories_treated_as_na = "Don't know",
    digits = 3,
    hide_for_crowd_if_category_k_below = hide_for_crowd_if_category_k_below,
    ...
  )
}

unit_tables <- function(...) {
  theme_table(mesos_var = "unit", mesos_group = "A", ...)
}

scores <- function(x) {
  stats::setNames(x[[2]], x[[1]])
}

testthat::test_that("a mean is scored for each respondent first", {
  out <- theme_table()
  testthat::expect_equal(names(out), c("Theme", "Mean", "N"))
  # T1: respondent means 1.5, 2, 3, 3, 2, 2, 2.5 and 1 ("Don't know" and NA
  # left out). T2: 3, 2, 2, 1 and 3.
  testthat::expect_equal(scores(out), c(T1 = 2.125, T2 = 2.2))
  testthat::expect_equal(out$N, c(8L, 5L))
})

testthat::test_that("theme_min_answered leaves out who answered too few", {
  # Only those who answered both questions of T1
  out <- theme_table(theme_min_answered = 1)
  testthat::expect_equal(scores(out)[["T1"]], 2)
  testthat::expect_equal(out$N[[1]], 5L)
})

testthat::test_that("a share is of the positive answers, in percent", {
  out <- theme_table(theme_score = "share", theme_positive = "High")
  testthat::expect_equal(names(out), c("Theme", "Share (%)", "N"))
  # T1: respondent shares 0, 0, 1, 1, .5, .5, .5 and 0
  testthat::expect_equal(scores(out)[["T1"]], 43.75)
  # Positive categories for each theme, from a data frame
  positive <- data.frame(theme = c("T1", "T1", "T2"), category = c("Mid", "High", "Low"))
  out <- theme_table(theme_score = "share", theme_positive = positive)
  # T1: 0.5, 1, 1, 1, 0.5, 0.5, 1, 0; T2: 0, 0, 0, 1, 0
  testthat::expect_equal(scores(out), c(T1 = 68.75, T2 = 20))
})

testthat::test_that("the default digits are 1 for a mean and 0 for a share", {
  out <- makeme(
    data = answers,
    type = "theme_table_html",
    themes = theme_rows,
    categories_treated_as_na = "Don't know"
  )
  testthat::expect_equal(out$Mean, round(c(2.125, 2.2), 1))
  out <- makeme(
    data = answers,
    type = "theme_table_html",
    themes = theme_rows,
    theme_score = "share",
    theme_positive = "High",
    categories_treated_as_na = "Don't know"
  )
  testthat::expect_equal(out[["Share (%)"]][[1]], 44)
})

testthat::test_that("survey data are weighted, and N is the respondents scored", {
  testthat::skip_if_not_installed("srvyr")
  design <- srvyr::as_survey_design(answers, weights = w)
  out <- makeme(
    data = design,
    dep = q1:q3,
    type = "theme_table_html",
    themes = theme_rows,
    categories_treated_as_na = "Don't know",
    digits = 3
  )
  # T1: (1.5 + 2 + 3 + 3 + 2 * (2 + 2 + 2.5 + 1)) / 12
  testthat::expect_equal(scores(out)[["T1"]], round(24.5 / 12, 3))
  testthat::expect_equal(out$N[[1]], 8L)
})

testthat::test_that("each crowd gets its own scores", {
  out <- unit_tables(crowd = c("target", "others"))
  testthat::expect_equal(names(out), c("Target", "Others"))
  testthat::expect_equal(scores(out$Target), c(T1 = 2.375, T2 = 3))
  testthat::expect_equal(scores(out$Others), c(T1 = 1.875, T2 = 2))
})

testthat::test_that("a theme is scored from the questions the hide rules leave", {
  # q2 has 2 valid answers in unit A
  out <- unit_tables(
    crowd = c("target", "all"),
    hide_for_crowd_if_valid_n_below = c(q2 = 3, 0)
  )
  testthat::expect_equal(scores(out$Target)[["T1"]], 2.25)
  testthat::expect_equal(scores(out$All)[["T1"]], 2.125)
})

testthat::test_that("a theme without questions left is hidden, for the others too", {
  # q3 has 1 valid answer in unit A
  out <- unit_tables(
    crowd = c("target", "others", "all"),
    hide_for_crowd_if_valid_n_below = c(q3 = 2, 0)
  )
  testthat::expect_equal(out$Target[[1]], "T1")
  testthat::expect_equal(out$Others[[1]], "T1")
  testthat::expect_equal(out$All[[1]], c("T1", "T2"))
})

testthat::test_that("a theme scored for too few respondents is hidden", {
  # Every question passes its threshold of 0; the themes need 6 respondents,
  # the value for the questions not named. T2 is scored for 5.
  out <- theme_table(hide_for_crowd_if_valid_n_below = c(q1 = 0, q2 = 0, q3 = 0, 6))
  testthat::expect_equal(out$Theme, "T1")
})

testthat::test_that("the others and the parent follow the target's hidden themes", {
  # Scored only by those who answered both, the target has 2 for T1 and the
  # others 3. With 3 needed, T1 is hidden for the target, so for the others.
  out <- unit_tables(
    crowd = c("target", "others", "all"),
    theme_min_answered = 1,
    hide_for_crowd_if_valid_n_below = c(q1 = 0, q2 = 0, q3 = 0, 3),
    simplify_output = FALSE
  )
  testthat::expect_null(out$Target)
  testthat::expect_null(out$Others)
  testthat::expect_equal(out$All$Theme, c("T1", "T2"))
})

testthat::test_that("hide_for_all_crowds_if_hidden_for_crowd hides a theme for every crowd", {
  out <- unit_tables(
    crowd = c("target", "all"),
    theme_min_answered = 1,
    hide_for_crowd_if_valid_n_below = c(q1 = 0, q2 = 0, q3 = 0, 3),
    hide_for_all_crowds_if_hidden_for_crowd = "target",
    simplify_output = FALSE
  )
  testthat::expect_equal(length(out), 0)
})

testthat::test_that("dep narrows the questions", {
  # q1 alone: 1, 2, 3, 3, 1, 1 and 2
  out <- theme_table(dep = q1)
  testthat::expect_equal(scores(out), c(T1 = round(13 / 7, 3)))
})

testthat::test_that("numbers are scored as they are", {
  numbers <- data.frame(a = c(1, 2, NA), b = c(3, NA, NA))
  out <- makeme(
    data = numbers,
    type = "theme_table_html",
    themes = data.frame(theme = "Numbers", variable = c("a", "b")),
    digits = 2,
    hide_for_crowd_if_category_k_below = 0
  )
  # Respondent means 2 and 2; the third answered nothing
  testthat::expect_equal(out$Mean, 2)
  testthat::expect_equal(out$N, 2L)
})

testthat::test_that("the headings can be translated", {
  out <- theme_table(
    translations = list(table_heading_theme = "Tema", table_heading_mean = "Snitt")
  )
  testthat::expect_equal(names(out), c("Tema", "Snitt", "N"))
  nb <- saros:::language_settings_nb()$makeme$translations
  testthat::expect_equal(nb$table_heading_theme, "Tema")
  testthat::expect_equal(nb$table_heading_share, "Andel (%)")
})

testthat::test_that("the figure draws a bar for each theme, the first at the top", {
  plot <- makeme(
    data = answers,
    type = "theme_plot_html",
    themes = theme_rows,
    categories_treated_as_na = "Don't know",
    data_label_decimal_symbol = ","
  )
  testthat::expect_s3_class(plot, "ggplot")
  testthat::expect_equal(plot$data$.label, c("2,1", "2,2"))
  testthat::expect_match(plot$data$.tooltip[[1]], "T1: 2,1 \\(N = 8\\)")
  built <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]
  # From the bottom up
  testthat::expect_equal(built$y$get_labels(), c("T2", "T1"))
})

testthat::test_that("the figure of shares runs from 0 to 100", {
  plot <- makeme(
    data = answers,
    type = "theme_plot_html",
    themes = theme_rows,
    theme_score = "share",
    theme_positive = "High",
    categories_treated_as_na = "Don't know"
  )
  built <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]
  testthat::expect_equal(built$x$limits, c(0, 100))
})

testthat::test_that("the arguments are checked", {
  testthat::expect_error(
    makeme(data = answers, type = "theme_table_html"),
    "themes.*is needed"
  )
  testthat::expect_error(
    theme_table(themes = data.frame(theme = "T", variable = "nope")),
    "not in"
  )
  testthat::expect_error(
    makeme(data = answers, type = "theme_table_html", themes = data.frame(x = 1)),
    "themes.*must be"
  )
  testthat::expect_error(theme_table(indep = unit), "does not take")
  testthat::expect_error(theme_table(theme_score = "share"), "theme_positive.*is needed")
  testthat::expect_error(
    theme_table(theme_score = "share", theme_positive = "Excellent"),
    "None of the positive categories"
  )
  testthat::expect_error(
    theme_table(
      theme_score = "share",
      theme_positive = data.frame(theme = "T1", category = "High")
    ),
    "no categories for the theme"
  )
  testthat::expect_error(theme_table(theme_min_answered = 2), "theme_min_answered")
  testthat::expect_error(theme_table(theme_score = "median"), "theme_score")
  testthat::expect_error(
    makeme(
      data = data.frame(a = c("x", "y")),
      type = "theme_table_html",
      themes = data.frame(theme = "T", variable = "a")
    ),
    "needs factors or numbers"
  )
})
