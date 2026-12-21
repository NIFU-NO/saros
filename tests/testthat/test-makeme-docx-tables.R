# The Word table types, cat_table_docx and chr_table_docx, had little or no
# test of their output (#712).

docx_table_cells <- function(doc) {
  s <- officer::docx_summary(doc)
  s[s$content_type == "table cell", , drop = FALSE]
}

for (type in c("cat_table_docx", "chr_table_docx")) {
  html_type <- sub("_docx$", "_html", type)
  call_args <- if (type == "cat_table_docx") {
    list(data = ex_survey, dep = quote(b_1:b_2), indep = quote(x1_sex))
  } else {
    list(data = ex_survey, dep = quote(open_comments))
  }
  make <- function(...) {
    rlang::eval_tidy(rlang::call2(makeme, !!!call_args, ...))
  }

  test_that(paste(type, "returns the table of its html type by default"), {
    out <- make(type = type)
    expect_s3_class(out, "data.frame")
    expect_gt(nrow(out), 0)
    expect_equal(
      as.data.frame(out),
      as.data.frame(make(type = html_type)),
      ignore_attr = TRUE
    )
  })

  test_that(paste(type, "puts the table in a Word document"), {
    tbl <- as.data.frame(make(type = type))
    doc <- make(type = type, docx_return_object = FALSE)
    expect_s3_class(doc, "rdocx")
    cells <- docx_table_cells(doc)
    # A header row and one row per row of the table
    expect_identical(max(cells$row_id), nrow(tbl) + 1L)
    expect_identical(max(cells$cell_id), ncol(tbl))
    expect_identical(cells$text[cells$row_id == 1L], names(tbl))
    expect_true(all(as.character(tbl[[1]]) %in% cells$text[cells$cell_id == 1L]))
  })

  test_that(paste(type, "writes the Word document to `path`"), {
    path <- withr::local_tempfile(fileext = ".docx")
    out <- make(type = type, docx_return_object = FALSE, path = path)
    expect_identical(
      normalizePath(as.character(out), winslash = "/"),
      normalizePath(path, winslash = "/")
    )
    expect_true(file.exists(path))
    cells <- docx_table_cells(officer::read_docx(path))
    expect_gt(nrow(cells), 0)
  })

  test_that(paste(type, "gives an empty data frame and no file when no rows are left"), {
    d <- ex_survey
    if (type == "cat_table_docx") d$b_1[] <- NA else d$open_comments <- NA_character_
    dep <- if (type == "cat_table_docx") quote(b_1) else quote(open_comments)
    path <- withr::local_tempfile(fileext = ".docx")
    for (return_object in c(TRUE, FALSE)) {
      out <- rlang::eval_tidy(rlang::call2(
        makeme, d, dep = dep, type = type,
        docx_return_object = return_object, path = path
      ))
      expect_identical(out, data.frame())
    }
    expect_false(file.exists(path))
  })
}

test_that("make_content() writes an empty Word document for a summary without rows", {
  # makeme() returns data.frame() before it gets here, but make_content() is
  # exported, and a summary without rows can reach it directly
  for (type in c("cat_table_docx", "chr_table_docx")) {
    empty <- data.frame()
    expect_equal(
      saros::make_content(type, data_summary = empty, docx_return_object = TRUE),
      data.frame(),
      info = type
    )
    expect_s3_class(
      saros::make_content(type, data_summary = empty, docx_return_object = FALSE),
      "rdocx"
    )
    path <- withr::local_tempfile(fileext = ".docx")
    saros::make_content(
      type,
      data_summary = empty,
      docx_return_object = FALSE,
      path = path
    )
    expect_true(file.exists(path), info = type)
  }
})
