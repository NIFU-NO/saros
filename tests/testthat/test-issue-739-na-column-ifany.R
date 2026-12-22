# With showNA = "ifany", cat_table_html had an NA (%) column also when no
# answer was missing, and the column was empty: the level "NA" was added
# whether or not a value was missing (#739).

na_col_739 <- "NA (%)"

test_that("showNA = 'ifany' leaves out the NA column when nothing is missing (#739)", {
  expect_false(anyNA(ex_survey[c("b_1", "b_2", "b_3")]))
  out <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html")
  expect_false(na_col_739 %in% names(out))
  out <- makeme(ex_survey, dep = b_1:b_3, indep = x1_sex, type = "cat_table_html")
  expect_false(na_col_739 %in% names(out))
  out <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_docx")
  expect_false(na_col_739 %in% names(out))
})

test_that("showNA = 'ifany' shows the NA column when an answer is missing (#739)", {
  d <- ex_survey
  d$b_2[1:4] <- NA
  out <- makeme(d, dep = b_1:b_3, type = "cat_table_html")
  expect_true(na_col_739 %in% names(out))
  expect_equal(sum(out[[na_col_739]] != ""), 1L)
})

test_that("showNA = 'always' keeps the NA column and 'never' leaves it out (#739)", {
  always <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html", showNA = "always")
  expect_true(na_col_739 %in% names(always))
  never <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html", showNA = "never")
  expect_false(na_col_739 %in% names(never))
  # The other columns are the same
  ifany <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html")
  expect_equal(ifany, always[names(always) != na_col_739], ignore_attr = TRUE)
  expect_equal(ifany, never, ignore_attr = TRUE)
})

test_that("drop_unused_na_level() drops only an unused level NA (#739)", {
  x <- factor(c("a", "b"), levels = c("a", "b", "NA"), ordered = TRUE)
  attr(x, "label") <- "A label"
  out <- drop_unused_na_level(x)
  expect_equal(levels(out), c("a", "b"))
  expect_true(is.ordered(out))
  expect_equal(attr(out, "label"), "A label")
  y <- factor(c("a", "NA"), levels = c("a", "b", "NA"))
  expect_identical(drop_unused_na_level(y), y)
})
