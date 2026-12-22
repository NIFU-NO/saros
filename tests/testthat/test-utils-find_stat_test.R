test_that("find_test2 handles one-sample numeric tests", {
  # One-sample t-test for numeric data
  result <- saros:::find_test2(c(1, 2, 3, 4, 5))

  expect_s3_class(result, "data.frame")
  expect_equal(ncol(result), 4)
  expect_equal(colnames(result), c(".bi_test", ".p_value", "y_type", "x_type"))
  expect_equal(result$.bi_test, "One-sample t-test")
  expect_equal(result$y_type, "numeric")
  expect_true(is.na(result$x_type))
  expect_type(result$.p_value, "double")
  expect_false(is.na(result$.p_value))
})

test_that("find_test2 handles one-sample factor tests", {
  # Chi-squared goodness-of-fit test for factor data
  # May produce warning about chi-squared approximation
  suppressWarnings(
    result <- saros:::find_test2(factor(c("a", "b", "a", "c", "b")))
  )

  expect_s3_class(result, "data.frame")
  expect_equal(result$.bi_test, "Chi-squared Goodness-of-Fit Test")
  expect_equal(result$y_type, "factor")
  expect_true(is.na(result$x_type))
  expect_type(result$.p_value, "double")
})

test_that("find_test2 handles ANOVA (numeric ~ factor)", {
  y <- c(1, 2, 3, 4, 5, 6)
  x <- factor(c("A", "A", "B", "B", "C", "C"))
  result <- saros:::find_test2(y, x)

  expect_equal(result$.bi_test, "ANOVA")
  expect_type(result$.p_value, "double")
})

test_that("find_test2 handles factor ~ numeric ANOVA", {
  y <- factor(c("A", "A", "B", "B", "C", "C"))
  x <- c(1, 2, 3, 4, 5, 6)
  result <- saros:::find_test2(y, x)

  # The numbers by the categories: the roles are swapped (#718)
  expect_equal(result$.bi_test, "ANOVA (indep by dep)")
  expect_equal(
    result$.p_value,
    summary(stats::aov(x ~ y))[[1]]$`Pr(>F)`[1]
  )
})

test_that("find_test2 handles chi-squared test (factor ~ factor)", {
  y <- factor(c("A", "A", "B", "B", "C", "C"))
  x <- factor(c("X", "Y", "X", "Y", "X", "Y"))
  result <- saros:::find_test2(y, x)

  expect_equal(result$.bi_test, "Chi-squared Test of Independence")
  expect_type(result$.p_value, "double")
})

test_that("find_test2 handles correlation test (numeric ~ numeric)", {
  # Spearman, not Pearson: survey scales are skewed and have ties (#718)
  y <- c(1, 2, 3, 4, 5, 6, 7)
  x <- c(2, 1, 4, 3, 6, 7, 5)
  result <- saros:::find_test2(y, x)

  expect_equal(result$.bi_test, "Spearman Rank Correlation")
  expect_equal(
    result$.p_value,
    stats::cor.test(y, x, method = "spearman")$p.value
  )
})

test_that("find_test2 handles Kruskal-Wallis test", {
  y <- ordered(c("Low", "Med", "High", "Low", "Med", "High"))
  x <- factor(c("A", "A", "B", "B", "C", "C"))
  result <- saros:::find_test2(y, x)

  expect_equal(result$.bi_test, "Kruskal-Wallis chisq")
  expect_type(result$.p_value, "double")
})

test_that("find_test2 handles Spearman correlation (ordered ~ numeric)", {
  # The p-value was always NA: cor.test() takes no factor (#718)
  y <- ordered(
    c("Low", "Med", "High", "Low", "Med", "High"),
    levels = c("Low", "Med", "High")
  )
  x <- c(1, 2, 3, 1, 3, 2)
  result <- saros:::find_test2(y, x)

  expect_equal(result$.bi_test, "Spearman Rank Correlation")
  expected <- stats::cor.test(
    as.integer(y),
    x,
    method = "spearman",
    exact = FALSE
  )$p.value
  expect_equal(result$.p_value, expected)
  expect_equal(saros:::find_test2(x, y)$.p_value, expected)
  expect_false(is.na(saros:::find_test2(y, y)$.p_value))
})

test_that("find_test2 handles ties without a warning (#718)", {
  y <- c(1, 1, 2, 2, 3, 3, 4, 4)
  x <- c(1, 2, 2, 3, 3, 4, 4, 4)
  expect_no_warning(result <- saros:::find_test2(y, x))
  expect_equal(
    result$.p_value,
    stats::cor.test(y, x, method = "spearman", exact = FALSE)$p.value
  )
})

test_that("find_test2 takes integers as numbers (#718)", {
  y <- c(1L, 2L, 3L, 4L, 5L, 6L)
  x <- factor(c("A", "A", "B", "B", "C", "C"))
  expect_equal(saros:::find_test2(y, x)$.bi_test, "ANOVA")
  expect_equal(saros:::find_test2(y)$.bi_test, "One-sample t-test")
  expect_false(is.na(saros:::find_test2(y)$.p_value))
  expect_equal(
    saros:::find_test2(y, rev(y))$.bi_test,
    "Spearman Rank Correlation"
  )
})

test_that("find_test2 tests one ordered factor for equal proportions (#718)", {
  y <- ordered(c("Low", "Med", "High", "Low", "Low", "Low"))
  suppressWarnings(result <- saros:::find_test2(y))
  expect_equal(result$.bi_test, "Chi-squared Goodness-of-Fit Test")
  expect_false(is.na(result$.p_value))
})

test_that("find_test2 ranks the ordered indep by an unordered dep (#718)", {
  # It ranked the level codes of the unordered dep by the ordered groups
  y <- factor(c("A", "A", "A", "B", "B", "B", "C", "C", "C"))
  x <- ordered(
    c("Lo", "Lo", "Mid", "Mid", "Hi", "Hi", "Lo", "Hi", "Hi"),
    levels = c("Lo", "Mid", "Hi")
  )
  result <- saros:::find_test2(y, x)
  expect_equal(result$.bi_test, "Kruskal-Wallis chisq (indep by dep)")
  expect_equal(result$.p_value, stats::kruskal.test(x ~ y)$p.value)
})

test_that("find_test2 handles errors gracefully", {
  # Test with insufficient data
  y <- c(1)
  x <- c(1)
  result <- saros:::find_test2(y, x)

  expect_true(is.na(result$.p_value))
  expect_type(result$.bi_test, "character")
})

test_that("find_test2 handles NA values", {
  y <- c(1, 2, NA, 4, 5)
  x <- c(2, 4, 6, NA, 10)
  result <- saros:::find_test2(y, x)

  expect_equal(result$.bi_test, "Spearman Rank Correlation")
  # The pairs with both values
  ok <- !is.na(y) & !is.na(x)
  expect_equal(
    result$.p_value,
    stats::cor.test(y[ok], x[ok], method = "spearman")$p.value
  )
})
