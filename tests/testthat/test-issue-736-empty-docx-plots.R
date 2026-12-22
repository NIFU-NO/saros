# make_content() for the Word charts stopped when there was nothing to draw,
# where the Word tables return an empty data frame and, with `docx_path`,
# write an empty document (#736). makeme() returns data.frame() before it
# gets here, but make_content() is exported and can be called directly.

docx_parts <- function(path) utils::unzip(path, list = TRUE)$Name

test_that("the Word charts give an empty data frame without anything to draw (#736)", {
  for (type in c("cat_plot_docx", "int_plot_docx")) {
    expect_equal(
      saros::make_content(type, data_summary = data.frame()),
      data.frame(),
      info = type
    )
    # int_plot_docx draws from the answers in `data`, not from the summary
    expect_equal(
      saros::make_content(
        type,
        data_summary = data.frame(),
        data = ex_survey[0, ],
        dep = "c_1"
      ),
      data.frame(),
      info = type
    )
  }
})

test_that("with docx_path, the Word charts write an empty document (#736)", {
  for (type in c("cat_plot_docx", "int_plot_docx")) {
    path <- withr::local_tempfile(fileext = ".docx")
    expect_equal(
      saros::make_content(type, data_summary = data.frame(), docx_path = path),
      data.frame(),
      info = type
    )
    expect_true(file.exists(path), info = type)
    parts <- docx_parts(path)
    expect_false(any(grepl("^word/(charts|media)/", parts)), info = type)
  }
})

test_that("the four Word types give the same for an empty summary (#736)", {
  types <- c("cat_plot_docx", "int_plot_docx", "cat_table_docx", "chr_table_docx")
  out <- lapply(types, function(type) {
    saros::make_content(type, data_summary = data.frame())
  })
  for (i in seq_along(types)) {
    expect_identical(out[[i]], data.frame(), info = types[[i]])
  }
})

test_that("a Word chart with answers is still drawn (#736)", {
  chart <- makeme(ex_survey, dep = b_1:b_2, type = "cat_plot_docx")
  expect_s3_class(chart, "ms_chart")
  figure <- makeme(ex_survey, dep = c_1:c_2, type = "int_plot_docx")
  expect_true(ggplot2::is_ggplot(figure))
})
