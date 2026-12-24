# makeme(sort_dep_by = <one category>) with indep stopped with a join error:
# the category was ranked once for each group of indep (#695).

# Ten answers per question, `yes` of them "Yes", in two groups of five
yes_no <- function(yes) {
  factor(c(rep("Yes", yes), rep("No", 10 - yes)), levels = c("No", "Yes"))
}

# "Yes": q1 3, q2 7, q3 5. Each group has both answers to each question.
three <- function() {
  data <- data.frame(
    group = factor(rep(c("a", "b"), 5)),
    q1 = yes_no(3),
    q2 = yes_no(7),
    q3 = yes_no(5)
  )
  for (q in c("q1", "q2", "q3")) {
    attr(data[[q]], "label") <- paste0("Share - ", q)
  }
  data
}

order_of <- function(..., indep = NULL) {
  out <- makeme(
    data = three(),
    dep = tidyselect::all_of(c("q1", "q2", "q3")),
    indep = {{ indep }},
    type = "cat_table_html",
    table_main_question_as_header = FALSE,
    sort_dep_by = "Yes",
    ...
  )
  unique(as.character(out$.variable_label))
}

testthat::test_that("one category sorts the questions when indep is set", {
  # By the count of "Yes" over the groups, as without indep
  for (descend in c(TRUE, FALSE)) {
    with_indep <- order_of(indep = "group", descend = descend)
    testthat::expect_equal(with_indep, order_of(descend = descend))
    testthat::expect_setequal(with_indep, c("q1", "q2", "q3"))
  }
  testthat::expect_equal(
    order_of(indep = "group", descend = TRUE),
    c("q2", "q3", "q1")
  )
  testthat::expect_equal(
    order_of(indep = "group", descend = FALSE),
    c("q1", "q3", "q2")
  )
})

testthat::test_that("the figure is sorted the same way", {
  p <- makeme(
    data = three(),
    dep = tidyselect::all_of(c("q1", "q2", "q3")),
    indep = "group",
    sort_dep_by = "Yes"
  )
  testthat::expect_s3_class(p, "ggplot")
  testthat::expect_equal(
    levels(droplevels(p$data$.variable_label)),
    levels(droplevels(
      makeme(
        data = three(),
        dep = tidyselect::all_of(c("q1", "q2", "q3")),
        sort_dep_by = "Yes"
      )$data$.variable_label
    ))
  )
})
