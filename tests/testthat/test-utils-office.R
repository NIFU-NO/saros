test_that("use_docx creates officer document from template path", {
  skip_if_not_installed("officer")

  # Create a temporary docx file for testing
  temp_docx <- tempfile(fileext = ".docx")
  doc <- officer::read_docx()
  print(doc, target = temp_docx)

  # Test with valid template path
  result <- use_docx(temp_docx)
  expect_s3_class(result, "rdocx")

  # Clean up
  unlink(temp_docx)
})

test_that("use_docx handles existing officer object", {
  skip_if_not_installed("officer")

  # Create an officer document
  doc <- officer::read_docx()

  # Pass existing object
  result <- use_docx(doc)
  expect_s3_class(result, "rdocx")
  expect_identical(result, doc)
})

test_that("use_docx creates default document when NULL", {
  skip_if_not_installed("officer")

  result <- use_docx(NULL)
  expect_s3_class(result, "rdocx")
})

test_that("use_docx handles invalid template path", {
  skip_if_not_installed("officer")

  # Non-existent file should return the input
  invalid_path <- "non_existent_file.docx"
  result <- use_docx(invalid_path)
  expect_equal(result, invalid_path)
})

test_that("use_docx handles invalid input types", {
  skip_if_not_installed("officer")

  # Non-character, non-single length should return input
  result <- use_docx(123)
  expect_equal(result, 123)

  result2 <- use_docx(c("file1.docx", "file2.docx"))
  expect_equal(result2, c("file1.docx", "file2.docx"))
})

test_that("get_docx_dims calculates document dimensions", {
  skip_if_not_installed("officer")

  doc <- officer::read_docx()
  dims <- get_docx_dims(doc)

  expect_type(dims, "double")
  expect_named(dims, c("w", "h"))
  expect_true(dims["w"] > 0)
  expect_true(dims["h"] > 0)
})

test_that("get_docx_dims accounts for margins", {
  skip_if_not_installed("officer")

  doc <- officer::read_docx()
  dims <- get_docx_dims(doc)

  # Get raw dimensions
  raw_dims <- officer::docx_dim(doc)

  # Check that margins are subtracted
  expect_true(dims["w"] < raw_dims$page[["width"]])
  expect_true(dims["h"] < raw_dims$page[["height"]])
})
