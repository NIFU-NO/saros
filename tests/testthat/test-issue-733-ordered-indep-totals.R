# makeme() stopped with an ordered indep and totals = TRUE: the rows
# copied into the total group got the levels of the groups and of the total,
# the rows themselves only those of the groups, and dplyr::bind_rows() does
# not combine ordered factors with different levels (#733).

data_733 <- function() {
  d <- ex_survey
  d$ord <- factor(d$x1_sex, ordered = TRUE)
  attr(d$ord, "label") <- attr(d$x1_sex, "label")
  d
}

test_that("crosstable_add_totals() gives an ordered indep the total as its last level (#733)", {
  d <- data_733()
  out <- crosstable_add_totals(
    d[c("b_1", "ord")],
    indep = "ord",
    translations = list(by_total = "Everyone")
  )
  expect_true(is.ordered(out$ord))
  expect_equal(levels(out$ord), c("Males", "Females", "Everyone"))
  # The rows keep their groups, and the copies are the total group
  expect_equal(nrow(out), 2L * nrow(d))
  expect_equal(as.character(out$ord[seq_len(nrow(d))]), as.character(d$ord))
  expect_true(all(out$ord[out$.saros_total_copy] == "Everyone"))
  expect_equal(attr(out$ord, "label"), attr(d$ord, "label"))
})

test_that("makeme() takes an ordered indep with totals = TRUE (#733)", {
  d <- data_733()
  types <- c("cat_table_html", "cat_plot_html", "sigtest_table_html")
  if (rlang::is_installed(c("flextable", "mschart", "officer"))) {
    types <- c(types, "cat_table_docx", "cat_plot_docx")
  }
  for (type in types) {
    expect_no_error(
      makeme(d, dep = b_1:b_2, indep = ord, totals = TRUE, type = type)
    )
  }
})

test_that("an ordered indep gives the totals of an unordered one (#733)", {
  d <- data_733()
  ordered_out <- makeme(
    d,
    dep = b_1:b_2,
    indep = ord,
    totals = TRUE,
    type = "cat_table_html"
  )
  unordered_out <- makeme(
    d,
    dep = b_1:b_2,
    indep = x1_sex,
    totals = TRUE,
    type = "cat_table_html"
  )
  # The groups in their own order, the total last
  expect_true(is.ordered(ordered_out[[2]]))
  expect_equal(
    as.character(unique(ordered_out[[2]])),
    c("Males", "Females", "Everyone")
  )
  expect_equal(
    as.character(ordered_out[[2]]),
    as.character(unordered_out[[2]])
  )
  expect_equal(
    as.data.frame(ordered_out[-2]),
    as.data.frame(unordered_out[-2])
  )
})

test_that("an ordered indep with a missing value keeps its NA group with totals (#733)", {
  d <- data_733()
  d$ord[1:5] <- NA
  out <- makeme(
    d,
    dep = b_1:b_2,
    indep = ord,
    totals = TRUE,
    type = "cat_table_html",
    showNA = "ifany"
  )
  expect_equal(
    unique(as.character(out[[2]])),
    # The missing group is the level "NA", as for an unordered indep
    c("Males", "Females", "Everyone", "NA")
  )
  out <- makeme(
    d,
    dep = b_1:b_2,
    indep = ord,
    totals = TRUE,
    type = "cat_table_html",
    showNA = "never"
  )
  expect_equal(
    unique(as.character(out[[2]])),
    c("Males", "Females", "Everyone")
  )
})
