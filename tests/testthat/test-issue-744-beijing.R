# The label of ex_survey$b_1 spelled the city "Bejing" (#744)

testthat::test_that("ex_survey spells Beijing (#744)", {
  testthat::expect_identical(
    attr(ex_survey$b_1, "label"),
    "How much do you like living in - Beijing"
  )
  labels <- unlist(lapply(ex_survey, attr, "label"))
  testthat::expect_false(any(grepl("Bejing", labels, fixed = TRUE)))
})
