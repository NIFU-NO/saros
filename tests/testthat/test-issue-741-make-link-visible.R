# make_link() returned its link invisibly, so a chunk that called it alone
# showed nothing (#741)

testthat::test_that("make_link() returns its link visibly (#741)", {
  folder <- withr::local_tempdir()
  testthat::expect_visible(make_link(data.frame(a = 1), folder = folder))
  testthat::expect_visible(
    make_link(list(data.frame(a = 1), data.frame(a = 2)), folder = folder)
  )
  link <- make_link(data.frame(a = 1), folder = folder)
  testthat::expect_s3_class(link, "AsIs")
  testthat::expect_match(link, "^\\[download figure data\\]\\(")
})
