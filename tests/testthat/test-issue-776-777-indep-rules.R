# #776, #777: hide a question when a category of indep has too few answers,
# or when (nearly) everyone in the crowd or in such a category gave the same.

groups_data <- function() {
  data.frame(
    # Men: 4 a, 2 b. Women: 3 a. No value: 1 a.
    q = factor(c("a", "a", "a", "a", "b", "b", "a", "a", "a", "a"), levels = c("a", "b", "c")),
    num = c(1, 2, 3, 4, 5, 6, 7, 7, 7, 1),
    g = factor(c(rep("m", 6), rep("f", 3), NA), levels = c("m", "f", "unused")),
    inst = c("A", "A", "A", "B", "B", "B", "A", "A", "B", "A")
  )
}
hidden <- function(..., data = groups_data(), dep = c("q", "num"), indep = "g") {
  keep_cols(data = data, dep = dep, indep = indep, ...)$hidden
}

testthat::test_that("hide_for_crowd_if_indep_n_below counts the answers in each category (#776)", {
  out <- hidden(hide_for_crowd_if_indep_n_below = 4, count_missing_indep = FALSE)
  testthat::expect_equal(out$variable, c("q", "num"))
  testthat::expect_equal(unique(out$rule), "hide_for_crowd_if_indep_n_below")
  testthat::expect_equal(out$threshold, c(4, 4))
  testthat::expect_equal(out$value, c(3, 3))
  testthat::expect_equal(
    nrow(hidden(hide_for_crowd_if_indep_n_below = 3, count_missing_indep = FALSE)),
    0
  )
  # Those without a value of indep are a group of their own when shown
  out <- hidden(hide_for_crowd_if_indep_n_below = 2)
  testthat::expect_equal(out$value, c(1, 1))

  # Valid answers count, not respondents; a group without any is not counted
  data <- groups_data()
  data$q[7:8] <- NA
  testthat::expect_equal(
    hidden(data = data, dep = "q", hide_for_crowd_if_indep_n_below = 2, count_missing_indep = FALSE)$value,
    1
  )
  data$q[7:9] <- NA
  testthat::expect_equal(
    nrow(hidden(data = data, dep = "q", hide_for_crowd_if_indep_n_below = 2, count_missing_indep = FALSE)),
    0
  )
  testthat::expect_equal(
    hidden(
      dep = "q",
      hide_for_crowd_if_indep_n_below = 3,
      categories_treated_as_na = "a",
      count_missing_indep = FALSE
    )$value,
    2
  )

  # Nothing to count without a categorical indep
  testthat::expect_equal(nrow(hidden(indep = NULL, hide_for_crowd_if_indep_n_below = 99)), 0)
  data$g <- as.numeric(data$g)
  testthat::expect_equal(
    nrow(hidden(data = data, dep = "q", hide_for_crowd_if_indep_n_below = 99)),
    0
  )
})

testthat::test_that("hide_for_crowd_if_other_answers_n_below finds groups that agree (#777)", {
  # Women all chose a, and all gave the number 7
  out <- hidden(hide_for_crowd_if_other_answers_n_below = 1, count_missing_indep = FALSE)
  testthat::expect_equal(out$variable, c("q", "num"))
  testthat::expect_equal(unique(out$rule), "hide_for_crowd_if_other_answers_n_below")
  testthat::expect_equal(out$value, c(0, 0))

  # The crowd as a whole, without indep: 2 of 10 did not choose a
  testthat::expect_equal(
    nrow(hidden(dep = "q", indep = NULL, hide_for_crowd_if_other_answers_n_below = 2)),
    0
  )
  out <- hidden(dep = "q", indep = NULL, hide_for_crowd_if_other_answers_n_below = 3)
  testthat::expect_equal(c(out$threshold, out$value), c(3, 2))

  # All but one
  data <- groups_data()
  data$q[7] <- "c"
  one_other <- function(n) {
    nrow(hidden(data = data, dep = "q", hide_for_crowd_if_other_answers_n_below = n, count_missing_indep = FALSE))
  }
  testthat::expect_equal(one_other(1), 0)
  testthat::expect_equal(one_other(2), 1)

  # A large group in which nearly all agree is shown
  large <- data.frame(q = factor(rep(c("a", "b"), c(950, 50))))
  testthat::expect_equal(
    nrow(hidden(data = large, dep = "q", indep = NULL, hide_for_crowd_if_other_answers_n_below = 2)),
    0
  )
})

testthat::test_that("the counts are those of a plain cross table (#776, #777)", {
  withr::local_seed(776)
  for (i in 1:25) {
    n <- sample(5:60, 1)
    data <- data.frame(
      q = factor(sample(c(letters[1:4], NA), n, replace = TRUE)),
      txt = sample(c("x", "y", NA), n, replace = TRUE),
      num = sample(c(0.1 + 0.2, 0.3, 1, NA), n, replace = TRUE),
      g = factor(sample(c("m", "f", NA), n, replace = TRUE)),
      h = sample(c("p", "q", "r"), n, replace = TRUE)
    )
    for (missing in c(TRUE, FALSE)) {
      keep <- function(...) {
        hidden(
          data = data,
          dep = c("q", "txt", "num"),
          indep = c("g", "h"),
          count_missing_indep = missing,
          ...
        )
      }
      by_group <- lapply(c("q", "txt", "num"), function(d) {
        tabs <- lapply(c("g", "h"), function(g) {
          table(
            as.character(data[[d]]),
            as.character(data[[g]]),
            useNA = "ifany"
          )
        })
        tabs <- lapply(tabs, function(t) {
          t <- t[!is.na(rownames(t)), , drop = FALSE]
          if (!missing) t <- t[, !is.na(colnames(t)), drop = FALSE]
          t[, colSums(t) > 0, drop = FALSE]
        })
        crowd <- table(as.character(data[[d]]))
        list(
          n = min(unlist(lapply(tabs, colSums))),
          other = min(
            sum(crowd) - max(crowd),
            unlist(lapply(tabs, function(t) colSums(t) - apply(t, 2, max)))
          )
        )
      })
      testthat::expect_equal(
        keep(hide_for_crowd_if_indep_n_below = 1000)$value,
        vapply(by_group, function(x) as.numeric(x$n), numeric(1))
      )
      testthat::expect_equal(
        keep(hide_for_crowd_if_other_answers_n_below = 1000)$value,
        vapply(by_group, function(x) as.numeric(x$other), numeric(1))
      )
    }
  }
})

testthat::test_that("makeme() hides the question, also for the others (#776, #777)", {
  data <- groups_data()
  data$q2 <- factor(rep(c("a", "b"), 5))
  shown <- function(...) {
    out <- do.call(
      makeme,
      list(
        data = data,
        dep = c("q", "q2"),
        indep = "g",
        type = "cat_table_html",
        showNA = "never",
        record_hidden = TRUE,
        ...
      )
    )
    record <- attr(out, "saros_hidden")
    lapply(record$hidden, function(x) setdiff(record$dep, x))
  }
  suppressWarnings({
    testthat::expect_equal(shown()$all, c("q", "q2"))
    testthat::expect_equal(shown(hide_for_crowd_if_other_answers_n_below = 1)$all, "q2")
    # Per question, as the other thresholds
    testthat::expect_equal(shown(hide_for_crowd_if_indep_n_below = c(q = 4, 0))$all, "q2")
    # At A all men chose a, and the others follow the target
    out <- shown(
      crowd = c("target", "others", "all"),
      mesos_var = "inst",
      mesos_group = "A",
      hide_for_crowd_if_other_answers_n_below = c(q = 1, 0)
    )
  })
  testthat::expect_equal(out$target, "q2")
  testthat::expect_equal(out$others, "q2")
})

testthat::test_that("those without a value of indep count where they are shown (#776)", {
  shows <- function(type, showNA) {
    shows_missing_indep(list(type = type, showNA = showNA))
  }
  testthat::expect_true(shows("cat_table_html", "ifany"))
  testthat::expect_false(shows("cat_table_html", "never"))
  testthat::expect_true(shows("int_plot_html", "never"))
  testthat::expect_false(shows("int_table_html", "ifany"))

  # And that is what the types do
  data <- groups_data()
  row_groups <- function(type, dep, showNA) {
    out <- suppressWarnings(do.call(
      makeme,
      list(data = data, dep = dep, indep = "g", type = type, showNA = showNA)
    ))
    anyNA(out$g) || "NA" %in% as.character(out$g)
  }
  testthat::expect_true(row_groups("cat_table_html", "q", "ifany"))
  testthat::expect_false(row_groups("cat_table_html", "q", "never"))
  testthat::expect_false(row_groups("int_table_html", "num", "ifany"))
})

testthat::test_that("the rules are validated, off by default and in the hide log (#776, #777)", {
  rules <- c("hide_for_crowd_if_indep_n_below", "hide_for_crowd_if_other_answers_n_below")
  testthat::expect_true(all(rules %in% hide_log_setting_args()))
  for (rule in rules) {
    testthat::expect_equal(formals(makeme)[[rule]], 0)
    call <- list(data = ex_survey, dep = "b_1", type = "cat_table_html")
    call[[rule]] <- 1.5
    testthat::expect_error(do.call(makeme, call), rule)
  }
})
