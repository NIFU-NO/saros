testthat::test_that("process_indep_factor_levels reverses the levels of an unordered indep", {
  data <- data.frame(indep1 = factor(c("A", "B", "C")), .category = c(1, 2, 3))
  result <- saros:::process_indep_factor_levels(data, indep = "indep1")
  testthat::expect_equal(levels(result$indep1), c("C", "B", "A"))
  testthat::expect_equal(result$.category, data$.category)
})

testthat::test_that("process_indep_factor_levels keeps the levels of an ordered indep", {
  data <- data.frame(
    indep1 = factor(c("A", "B", "C"), ordered = TRUE),
    .category = c(1, 2, 3)
  )
  result <- saros:::process_indep_factor_levels(data, indep = "indep1")
  testthat::expect_equal(levels(result$indep1), c("A", "B", "C"))
  testthat::expect_true(is.ordered(result$indep1))
})

testthat::test_that("process_indep_factor_levels leaves data without an indep alone", {
  data <- data.frame(.category = c(1, 2, 3))
  testthat::expect_equal(saros:::process_indep_factor_levels(data), data)
})

testthat::test_that("process_indep_factor_levels handles an empty data frame", {
  data <- data.frame(indep1 = factor(), .category = factor())
  result <- saros:::process_indep_factor_levels(data, indep = "indep1")
  testthat::expect_equal(result, data)
})
