# #362: quarto_docx_post_render() repairs the tables that Quarto puts in a
# one-cell table of their own in Word files.

w_ns <- "http://schemas.openxmlformats.org/wordprocessingml/2006/main"

# The XML as Quarto 1.9 writes it
cell <- function(text, jc = NULL, style = "Compact") {
  paste0(
    "<w:tc><w:tcPr /><w:p><w:pPr>",
    if (!is.null(style)) sprintf('<w:pStyle w:val="%s" />', style),
    paste(sprintf('<w:jc w:val="%s" />', jc), collapse = ""),
    '</w:pPr><w:r><w:t xml:space="preserve">', text, "</w:t></w:r></w:p></w:tc>"
  )
}
table_xml <- function(...) {
  paste0(
    '<w:tbl><w:tblPr><w:tblStyle w:val="Table" />',
    '<w:tblW w:type="auto" w:w="0" /></w:tblPr><w:tr>', ..., "</w:tr></w:tbl>"
  )
}
float_xml <- function(table, end = "") {
  paste0(
    '<w:tbl><w:tblPr><w:tblStyle w:val="Table" />',
    '<w:tblW w:type="pct" w:w="5000" /><w:tblLayout w:type="fixed" />',
    '</w:tblPr><w:tblGrid><w:gridCol w:w="7920" /></w:tblGrid><w:tr><w:tc>',
    '<w:tcPr /><w:bookmarkStart w:id="20" w:name="tbl-x" />',
    '<w:p><w:pPr><w:jc w:val="center" /></w:pPr>',
    '<w:r><w:t xml:space="preserve">Caption</w:t></w:r>',
    '<w:r><w:t xml:space="preserve"> </w:t></w:r></w:p>',
    table, '<w:bookmarkEnd w:id="20" />', end, "</w:tc></w:tr></w:tbl>"
  )
}
document_xml <- function(...) {
  xml2::read_xml(
    paste0(
      '<?xml version="1.0" encoding="UTF-8"?>',
      '<w:document xmlns:w="', w_ns, '"><w:body>', ..., "</w:body></w:document>"
    ),
    options = character()
  )
}
find <- function(x, xpath) xml2::xml_find_all(x, xpath, ns = c(w = w_ns))
alignments <- function(xml) {
  vapply(
    find(xml, "//w:tbl/w:tr/w:tc/w:tbl/w:tr/w:tc/w:p/w:pPr"),
    function(p) paste(xml2::xml_attr(find(p, "./w:jc"), "val"), collapse = " "),
    character(1)
  )
}
docx_with <- function(xml, env = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".docx", .local_envir = env)
  folder <- withr::local_tempdir(.local_envir = env)
  print(officer::read_docx(), target = path)
  officer::unpack_folder(path, folder)
  xml2::write_xml(xml, file.path(folder, "word", "document.xml"), options = "as_xml")
  officer::pack_folder(folder, path)
  path
}
part_of <- function(path, part) {
  folder <- withr::local_tempdir()
  officer::unpack_folder(path, folder)
  file <- file.path(folder, part)
  readBin(file, "raw", n = file.size(file))
}
document_of <- function(path) {
  xml2::read_xml(part_of(path, "word/document.xml"), options = character())
}

test_that("columns get their own alignment and fit their contents (#362)", {
  xml <- document_xml(float_xml(
    table_xml(
      cell("left", c("left", "center")),
      cell("right", c("right", "center")),
      cell("centred", c("center", "center")),
      cell("default", "center")
    ),
    end = "<w:p />"
  ))
  expect_equal(repair_table_floats(xml), 1)
  expect_equal(alignments(xml), c("left", "right", "center", ""))
  expect_length(find(xml, "//w:tblLayout"), 0)
  # The caption keeps its place, and no paragraph is added
  expect_length(find(xml, "/w:document/w:body/w:tbl/w:tr/w:tc/w:p"), 2)
  expect_length(find(xml, "/w:document/w:body/w:tbl/w:tr/w:tc/w:p/w:pPr/w:jc"), 1)

  # Repairing it again changes nothing: the centred column stays centred
  before <- as.character(xml)
  expect_equal(repair_table_floats(xml), 0)
  expect_equal(as.character(xml), before)
})

test_that("a cell that ends with a table gets a paragraph at its end (#362)", {
  # As from gt, flextable and tinytable: alignments of their own, which stay
  raw <- table_xml(
    cell("a", "center", style = NULL),
    cell("b", "right", style = NULL)
  )
  xml <- document_xml(float_xml(raw))
  expect_equal(repair_table_floats(xml), 2)
  expect_equal(alignments(xml), c("center", "right"))
  last <- find(xml, "/w:document/w:body/w:tbl/w:tr/w:tc/*[last()]")
  expect_equal(xml2::xml_name(last), "p")
  expect_equal(repair_table_floats(xml), 0)

  # Also outside the table floats, as in a simple callout
  callout <- document_xml(
    "<w:tbl><w:tblPr /><w:tr>", cell("icon"), "<w:tc><w:p />", raw,
    "</w:tc></w:tr></w:tbl>"
  )
  expect_equal(repair_table_floats(callout), 1)
  expect_equal(repair_table_floats(callout), 0)
})

test_that("other tables are left as they are (#362)", {
  figure <- float_xml("<w:p />")
  plain <- table_xml(cell("a", "center"), cell("b", "left"))
  # A table with a fixed layout and two cells, as from layout-ncol
  panel <- paste0(
    '<w:tbl><w:tblPr><w:tblStyle w:val="Table" /><w:tblLayout w:type="fixed" />',
    "</w:tblPr><w:tr><w:tc>", plain, "<w:p /></w:tc><w:tc>", plain,
    "<w:p /></w:tc></w:tr></w:tbl>"
  )
  xml <- document_xml(figure, plain, panel)
  before <- as.character(xml)
  expect_equal(repair_table_floats(xml), 0)
  expect_equal(as.character(xml), before)
})

test_that("quarto_docx_post_render() rewrites only the text of the document (#362)", {
  path <- docx_with(document_xml(float_xml(
    table_xml(cell("\u00e6\u00f8\u00e5", c("left", "center")))
  )))
  untouched <- withr::local_tempfile(fileext = ".docx")
  print(officer::read_docx(), target = untouched)
  sums <- tools::md5sum(untouched)
  core <- part_of(path, "docProps/core.xml")
  text <- xml2::xml_text(find(document_of(path), "//w:t"))

  expect_message(
    changed <- quarto_docx_post_render(c(path, untouched, "page.html")),
    "Repaired"
  )
  expect_equal(changed, path)
  xml <- document_of(path)
  expect_length(find(xml, "//w:tblLayout"), 0)
  expect_equal(alignments(xml), "left")
  # The text, with the space on its own, and the properties are the same
  expect_equal(xml2::xml_text(find(xml, "//w:t")), text)
  expect_true(" " %in% text)
  expect_equal(part_of(path, "docProps/core.xml"), core)
  expect_no_error(officer::read_docx(path))
  # A file with nothing to repair is not written
  expect_equal(tools::md5sum(untouched), sums)
  sums <- tools::md5sum(path)
  expect_equal(quarto_docx_post_render(path), character())
  expect_equal(tools::md5sum(path), sums)
})

test_that("quarto_docx_post_render() takes its files from Quarto (#362)", {
  path <- docx_with(document_xml(float_xml(table_xml(cell("a")))))
  withr::local_envvar(
    QUARTO_PROJECT_OUTPUT_FILES = paste("index.html", path, sep = "\n")
  )
  expect_equal(suppressMessages(quarto_docx_post_render()), path)
  expect_message(
    expect_equal(quarto_docx_post_render("index.html"), character()),
    "No Word files"
  )
  expect_error(quarto_docx_post_render(1), "output_files")
})

test_that("a file that cannot be repaired gives a warning, and the others are repaired (#362)", {
  path <- docx_with(document_xml(float_xml(table_xml(cell("a")))))
  broken <- withr::local_tempfile(fileext = ".docx")
  writeLines("not a Word file", broken)
  suppressMessages(expect_warning(
    expect_warning(
      changed <- quarto_docx_post_render(c(broken, "missing.docx", path)),
      "were not repaired"
    ),
    "does not exist"
  ))
  expect_equal(changed, path)
})

test_that("the tables of a document rendered with Quarto are repaired (#362)", {
  skip_on_cran()
  skip_if(!nzchar(Sys.which("quarto")), "Quarto is not installed")
  folder <- withr::local_tempdir()
  withr::local_dir(folder)
  writeLines(
    c(
      "---", "title: Test", "format: docx", "---", "",
      "::: {#tbl-pandoc}", "", "| Item | N |", "|:-----|--:|", "| a | 1 |", "",
      "Caption", "", ":::", "",
      "::: {#tbl-raw}", "", "```{=openxml}",
      "<w:tbl><w:tblPr/><w:tr><w:tc><w:p/></w:tc></w:tr></w:tbl>", "```", "",
      "Caption", "", ":::"
    ),
    "test.qmd"
  )
  out <- suppressWarnings(
    system2("quarto", c("render", "test.qmd"), stdout = TRUE, stderr = TRUE)
  )
  skip_if(!file.exists("test.docx"), "Quarto could not render the document")

  suppressMessages(quarto_docx_post_render("test.docx"))
  xml <- document_of("test.docx")
  # No inner table in a fixed layout, no cell that ends with a table, and
  # the alignment of the columns
  expect_length(find(xml, "//w:tbl[w:tblPr/w:tblLayout]//w:tbl"), 0)
  expect_length(find(xml, "//w:tc[*[last()][self::w:tbl]]"), 0)
  item <- find(xml, "//w:p[w:pPr/w:pStyle/@w:val = 'Compact'][.//w:t = '1']")
  expect_length(item, 1)
  expect_equal(xml2::xml_attr(find(item, "./w:pPr/w:jc"), "val"), "right")
})
