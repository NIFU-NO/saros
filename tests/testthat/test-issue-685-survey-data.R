# makeme() stopped on survey data, whatever the type: it selected the
# variables in the design as if it were a data frame (#685). The survey
# summaries are weighted; the N everywhere is the number of respondents, as
# the hide rules count it, and `data_label = "count"` is the weighted count.

survey_fixture <- function(weights = rep(c(1, 2, 3), 9)) {
  lv <- c("Low", "Some", "High")
  d <- data.frame(
    q1 = factor(rep(lv, c(3, 4, 20)), lv, ordered = TRUE),
    q2 = factor(rep(lv, c(9, 9, 9)), lv, ordered = TRUE),
    g = factor(rep(c("a", "b", "c"), 9)),
    h = factor(rep(c("x", "y"), c(13, 14))),
    w = weights
  )
  d$q2[1:2] <- NA
  attr(d$q1, "label") <- "Topic - Q1"
  attr(d$q2, "label") <- "Topic - Q2"
  d
}

summary_cols <- c(
  ".variable_name",
  ".category",
  ".count",
  ".count_per_dep",
  ".count_per_indep_group",
  ".proportion",
  ".mean",
  ".median",
  ".data_label"
)

plot_summary <- function(p, indep = NULL) {
  out <- as.data.frame(p$data)[, c(summary_cols, indep), drop = FALSE]
  out[order(out$.variable_name, as.character(out$.category)), , drop = FALSE]
}

test_that("makeme() takes a tbl_svy and a survey.design (#685)", {
  skip_if_not_installed("srvyr")
  skip_if_not_installed("survey")
  d <- survey_fixture()
  svy <- srvyr::as_survey_design(d, ids = 1, weights = w)
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d)

  expect_no_warning(p1 <- makeme(svy, dep = q1:q2))
  expect_s3_class(p1, "ggplot")
  expect_no_warning(p2 <- makeme(design, dep = q1:q2))
  expect_equal(plot_summary(p2), plot_summary(p1))

  tab <- makeme(svy, dep = q1:q2, indep = g, type = "cat_table_html")
  expect_s3_class(tab, "data.frame")
  # The labels are kept: no "No variable labels found" warning, and the
  # questions are named by their labels
  expect_true(all(c("Q1", "Q2") %in% as.character(tab[[1]])))

  expect_s3_class(
    makeme(svy, dep = q1:q2, type = "cat_plot_docx"),
    "ms_chart"
  )
  expect_s3_class(
    makeme(svy, dep = q1:q2, indep = g, type = "cat_table_docx"),
    "data.frame"
  )
})

test_that("with equal weights, survey data give what the data frame gives (#685)", {
  skip_if_not_installed("srvyr")
  skip_if_not_installed("survey")
  d <- survey_fixture(weights = rep(1, 27))
  svy <- srvyr::as_survey_design(d, ids = 1, weights = w)

  for (show in c("ifany", "always", "never")) {
    for (label in c("percentage_bare", "mean", "median", "count")) {
      args <- list(
        dep = c("q1", "q2"),
        indep = "g",
        showNA = show,
        data_label = label,
        categories_treated_as_na = "Some"
      )
      expected <- do.call(makeme, c(list(data = d), args))
      actual <- do.call(makeme, c(list(data = svy), args))
      expect_equal(
        plot_summary(actual, "g"),
        plot_summary(expected, "g"),
        ignore_attr = TRUE,
        info = paste(show, label)
      )
    }
  }

  # Totals, crowds and a table
  expect_equal(
    makeme(svy, dep = q1:q2, indep = g, totals = TRUE, type = "cat_table_html"),
    makeme(d, dep = q1:q2, indep = g, totals = TRUE, type = "cat_table_html"),
    ignore_attr = TRUE
  )
  crowds <- list(
    dep = c("q1", "q2"),
    crowd = c("target", "others", "all"),
    mesos_var = "g",
    mesos_group = "a",
    type = "cat_table_html"
  )
  expect_equal(
    do.call(makeme, c(list(data = svy), crowds)),
    do.call(makeme, c(list(data = d), crowds)),
    ignore_attr = TRUE
  )
})

test_that("survey results are weighted, and N counts respondents (#685)", {
  skip_if_not_installed("srvyr")
  skip_if_not_installed("survey")
  d <- survey_fixture()
  svy <- srvyr::as_survey_design(d, ids = 1, weights = w)

  p <- makeme(svy, dep = q1, data_label = "mean")
  out <- as.data.frame(p$data)
  q1 <- as.integer(d$q1)
  expect_equal(
    out$.proportion[out$.category == "High"],
    sum(d$w[q1 == 3]) / sum(d$w)
  )
  expect_equal(unique(out$.mean), stats::weighted.mean(q1, d$w))
  # The weighted count, the estimate behind the bar
  expect_equal(out$.count[out$.category == "High"], sum(d$w[q1 == 3]))
  # The N: the 27 respondents, not the 54 of the weights
  expect_equal(unique(out$.count_per_dep), 27)
  expect_equal(unique(out$.count_per_indep_group), 27)
  expect_equal(
    out$.count_respondents[out$.category == "High"],
    sum(q1 == 3)
  )

  tab <- makeme(svy, dep = q1, indep = g, type = "cat_table_html")
  expect_equal(tab[[ncol(tab)]], c(9, 9, 9), ignore_attr = TRUE)

  counts <- makeme(
    svy,
    dep = q1,
    indep = g,
    type = "cat_table_html",
    data_label = "count"
  )
  # In group c, every weight is 3
  expect_equal(
    counts[counts$g == "c", "High", drop = TRUE],
    as.character(3 * sum(q1 == 3 & d$g == "c"))
  )

  # N in labels and in the range of the categories: q1 has 20 respondents
  # in "High", q2 has 9
  p <- makeme(
    svy,
    dep = q1:q2,
    add_n_to_dep_label = TRUE,
    add_n_to_category = TRUE
  )
  expect_match(levels(p$data$.variable_label), "(N = 27)", fixed = TRUE)
  expect_true("High (N = [9,20])" %in% levels(p$data$.category))
  expect_equal(n_range2(p), "27")
})

test_that("a survey median is weighted, also for a single answer (#685)", {
  skip_if_not_installed("srvyr")
  skip_if_not_installed("survey")
  expect_equal(weighted_median(c(1, 2, 3, 4), c(1, 1, 1, 1)), 2.5)
  expect_equal(weighted_median(c(1, 2, 3), c(1, 1, 1)), 2)
  expect_equal(weighted_median(c(1, 2, 3, 4), c(1, 1, 1, 5)), 4)
  expect_equal(weighted_median(c(3, NA, 1), c(1, 1, 0)), 3)
  expect_equal(weighted_median(numeric(), numeric()), NA_real_)

  d <- survey_fixture()
  d$h[1] <- NA
  d$h <- factor(ifelse(seq_len(27) == 2, "z", as.character(d$h)))
  svy <- srvyr::as_survey_design(d, ids = 1, weights = w)
  expect_no_warning(
    p <- makeme(svy, dep = q1, indep = h, data_label = "median", showNA = "never")
  )
  out <- as.data.frame(p$data)
  expect_equal(unique(out$.median[startsWith(as.character(out$h), "z")]), 1)
})

test_that("a calibrated design leaves out the rows outside a crowd (#685)", {
  skip_if_not_installed("srvyr")
  skip_if_not_installed("survey")
  d <- survey_fixture()
  d$q1[c(1, 5)] <- NA
  design <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  population <- data.frame(g = c("a", "b", "c"), Freq = c(100, 200, 300))
  calibrated <- survey::postStratify(design, ~g, population)

  expect_no_warning(
    out <- makeme(
      calibrated,
      dep = q1,
      indep = h,
      crowd = c("target", "others"),
      mesos_var = "g",
      mesos_group = "a",
      data_label = "median",
      showNA = "never",
      simplify_output = FALSE
    )
  )
  target <- as.data.frame(out[[1]]$data)
  # Only cells with respondents: no "Low", which only the others have
  expect_false("Low" %in% as.character(target$.category))
  expect_true(all(target$.count_respondents > 0))
  in_target <- d$g == "a" & !is.na(d$q1)
  # The respondents of each group: 4 and 4
  expect_setequal(
    target$.count_per_indep_group,
    as.vector(table(d$h[in_target]))
  )
})

test_that("the survey crosstable gives the means with an indep (#685)", {
  skip_if_not_installed("srvyr")
  skip_if_not_installed("survey")
  d <- survey_fixture(weights = rep(1, 27))
  svy <- srvyr::as_survey_design(d, ids = 1, weights = w)
  out <- crosstable(svy, dep = "q1", indep = "g")
  expect_false(anyNA(out$.mean))
  expect_false(anyNA(out$.median))
  expect_equal(
    out$.mean,
    crosstable(d, dep = "q1", indep = "g")$.mean
  )
})

test_that("makeme() names the types that do not support survey data (#685)", {
  skip_if_not_installed("srvyr")
  skip_if_not_installed("survey")
  d <- survey_fixture()
  d$n1 <- seq_len(27)
  svy <- srvyr::as_survey_design(d, ids = 1, weights = w)
  expect_error(
    makeme(svy, dep = n1, type = "int_table_html"),
    "does not support survey data"
  )
  expect_error(
    makeme(svy, dep = q1, indep = g, type = "sigtest_table_html"),
    "cat_plot_html"
  )
})
