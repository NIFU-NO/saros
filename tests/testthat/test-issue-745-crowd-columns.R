# Each crowd's data held every column of the data that the hide rules kept,
# used or not, and a call with crowds paid for each of them. It now holds
# the columns that the arguments of makeme() name (#745).

# A make_content() method of one's own that records the data it gets
local_columns_method_745 <- function() {
  seen <- new.env()
  seen$data <- list()
  registerS3method(
    "make_content",
    "columns_745",
    function(type, ...) {
      dots <- rlang::list2(...)
      seen$data[[length(seen$data) + 1]] <- dots$data
      data.frame(n = nrow(dots$data))
    },
    envir = asNamespace("saros")
  )
  seen
}

wide_745 <- function() {
  data <- ex_survey
  data$unused_1 <- seq_len(nrow(data))
  data$unused_2 <- "x"
  data$programme <- paste(
    data$f_uni,
    rep(c("Law", "Medicine"), length.out = nrow(data))
  )
  data$region <- ifelse(data$f_uni %in% c("Uni of A", "Uni of B"), "North", "South")
  data
}

test_that("a crowd's data has the columns the arguments name (#745)", {
  seen <- local_columns_method_745()
  data <- wide_745()
  makeme(
    data,
    dep = b_1:b_3,
    indep = x1_sex,
    type = "columns_745",
    crowd = c("target", "others", "all"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    mesos_parent_var = "region",
    hide_coverage_unit_var = "programme"
  )
  expect_length(seen$data, 3)
  expected <- intersect(
    names(data),
    c("b_1", "b_2", "b_3", "x1_sex", "f_uni", "region", "programme")
  )
  for (crowd_data in seen$data) {
    expect_equal(names(crowd_data), expected)
  }
  # The rows of each crowd
  expect_equal(nrow(seen$data[[1]]), sum(data$f_uni == "Uni of A"))
  expect_equal(nrow(seen$data[[3]]), nrow(data))
})

test_that("a question hidden for a crowd is not in its data (#745)", {
  seen <- local_columns_method_745()
  makeme(
    ex_survey,
    dep = b_1:b_3,
    type = "columns_745",
    crowd = c("target", "all"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    hide_for_crowd_if_valid_n_below = c(b_1 = 100, 10)
  )
  expect_false("b_1" %in% names(seen$data[[1]]))
  expect_true("b_1" %in% names(seen$data[[2]]))
})

test_that(".variable_position is still the column in the data (#745)", {
  data <- wide_745()
  position <- function(v) match(v, names(data))
  args <- list(
    data = data,
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A"
  )
  cat_table <- do.call(
    makeme,
    c(args, list(dep = c("b_1", "b_2", "b_3"), type = "cat_table_html"))
  )
  plot <- do.call(makeme, c(args, list(dep = c("b_1", "b_2", "b_3"))))
  int_table <- do.call(
    makeme,
    c(args, list(dep = c("c_1", "c_2"), type = "int_table_html"))
  )
  sigtest <- do.call(
    makeme,
    c(args, list(dep = c("b_1", "b_2", "b_3"), indep = "x1_sex", type = "sigtest_table_html"))
  )
  for (crowd in names(cat_table)) {
    expect_setequal(unique(plot[[crowd]]$data$.variable_position), position(c("b_1", "b_2", "b_3")))
    expect_equal(sigtest[[crowd]]$.variable_position_Males, position(c("b_1", "b_2", "b_3")))
  }
  # The int table and the cat table show no positions, but sort by them
  expect_equal(nrow(int_table[[1]]), 2)
  expect_equal(nrow(cat_table[[1]]), 3)
})

test_that("column_positions() falls back to the columns of the data (#745)", {
  data <- data.frame(a = 1, b = 2, c = 3)
  expect_equal(column_positions(data, c("c", "a", "z")), c(3L, 1L, NA))
  attr(data, "saros_column_positions") <- c(a = 4L, b = 9L, c = 12L)
  expect_equal(column_positions(data, c("c", "a", "z")), c(12L, 4L, NA))
})
