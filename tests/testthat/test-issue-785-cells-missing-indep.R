# #785: hide_for_crowd_if_cell_n_below counts the respondents without a value
# of indep where the output shows them as a category.

# 24 respondents in four cells of 6, and one without a value of g
cells_data <- function() {
  data.frame(
    q = factor(c(rep(c("a", "b"), 12), "a"), levels = c("a", "b")),
    g = factor(c(rep(c("m", "f"), each = 12), NA))
  )
}

rule <- "hide_for_crowd_if_cell_n_below"

hidden_cells <- function(..., data = cells_data(), indep = "g") {
  keep_cols(data = data, dep = "q", indep = indep, ...)$hidden
}

testthat::test_that("the cells of respondents without a value of indep count when shown (#785)", {
  out <- hidden_cells(hide_for_crowd_if_cell_n_below = 3)
  testthat::expect_equal(out$rule, rule)
  testthat::expect_equal(out$value, 1)
  testthat::expect_equal(
    nrow(hidden_cells(hide_for_crowd_if_cell_n_below = 6, count_missing_indep = FALSE)),
    0
  )
  testthat::expect_equal(nrow(hidden_cells(hide_for_crowd_if_cell_n_below = 1)), 0)

  # Only valid answers make a cell
  data <- cells_data()
  data$q[25] <- NA
  testthat::expect_equal(nrow(hidden_cells(data = data, hide_for_crowd_if_cell_n_below = 6)), 0)
  data <- rbind(data, data.frame(q = c("a", "a"), g = NA))
  testthat::expect_equal(hidden_cells(data = data, hide_for_crowd_if_cell_n_below = 6)$value, 2)

  # Text as well as factors, and the smallest over all indep
  data <- cells_data()
  data$g <- as.character(data$g)
  data$h <- rep("x", 25)
  testthat::expect_equal(
    hidden_cells(data = data, indep = c("h", "g"), hide_for_crowd_if_cell_n_below = 3)$value,
    1
  )
  # A numeric indep has no category for them
  data$g <- c(rep(1:2, each = 12), NA)
  testthat::expect_equal(nrow(hidden_cells(data = data, hide_for_crowd_if_cell_n_below = 6)), 0)
})

testthat::test_that("a question answered only without a value of indep stays hidden (#785)", {
  data <- cells_data()
  data$q[1:24] <- NA
  for (count in c(TRUE, FALSE)) {
    out <- hidden_cells(data = data, count_missing_indep = count)
    testthat::expect_equal(out$rule, rule)
    testthat::expect_equal(out$value, 0)
  }
})

testthat::test_that("the smallest cell equals that of a cross table (#785)", {
  set.seed(785)
  for (i in 1:30) {
    data <- data.frame(
      q = factor(sample(c("a", "b", "c", NA), 60, TRUE)),
      g = factor(sample(c("m", "f", "o", NA), 60, TRUE, c(4, 4, 2, 1)))
    )
    for (count in c(TRUE, FALSE)) {
      cells <- table(data$q, data$g, useNA = if (count) "ifany" else "no")
      cells <- cells[!is.na(rownames(cells)), ]
      testthat::expect_equal(
        hidden_cells(
          data = data,
          hide_for_crowd_if_cell_n_below = 1000,
          count_missing_indep = count
        )$value,
        min(cells[cells > 0])
      )
    }
  }
})

testthat::test_that("makeme() follows showNA (#785)", {
  data <- cells_data()
  attr(data$q, "label") <- "Question"
  attr(data$g, "label") <- "Group"
  n_hidden <- function(type, ...) {
    out <- makeme(
      data = data,
      dep = q,
      indep = g,
      type = type,
      record_hidden = TRUE,
      ...
    )
    length(attr(out, "saros_hidden")$hidden$all)
  }
  for (type in c("cat_table_html", "cat_plot_html")) {
    testthat::expect_equal(n_hidden(type, hide_for_crowd_if_cell_n_below = 3), 1, info = type)
    testthat::expect_equal(
      n_hidden(type, hide_for_crowd_if_cell_n_below = 3, showNA = "never"),
      0,
      info = type
    )
    testthat::expect_equal(n_hidden(type), 0, info = type)
  }
  # The row that the rule let through
  out <- makeme(data, dep = q, indep = g, type = "cat_table_html")
  testthat::expect_equal(out[["Total (N)"]][is.na(out$Group) | out$Group == "NA"], 1)
})
