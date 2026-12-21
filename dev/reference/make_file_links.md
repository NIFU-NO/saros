# Create Markdown Links to Files with Document Titles

Scans a folder for files matching a pattern and generates a markdown
list with links to each file. The link text is extracted from the
document's title metadata (for DOCX, PPTX, PDF files) or uses the
filename as fallback.

## Usage

``` r
make_file_links(
  folder = ".",
  pattern = "",
  bullet_style = "-",
  recurse = FALSE,
  relative_links = TRUE
)
```

## Arguments

- folder:

  String. Path to the folder containing files. Defaults to current
  directory (`"."`).

- pattern:

  String. Regular expression pattern for file matching (e.g.,
  `"\\.pptx$"`, `"\\.pdf$"`, `"^report_.*\\.docx$"`). Defaults to `""`
  (all files).

- bullet_style:

  String. Markdown list style. One of `"-"` (unordered), `"*"`
  (unordered), or `"1."` (ordered). Defaults to `"-"`.

- recurse:

  Logical. Whether to search recursively in subdirectories. Defaults to
  `FALSE`.

- relative_links:

  Logical. Whether to use relative or absolute paths in links. If
  `TRUE`, paths are relative to `folder`. If `FALSE`, uses absolute
  paths. Defaults to `TRUE`.

## Value

A character string containing a markdown-formatted list of links. Each
line contains a bullet point and a link with the document title as link
text. Returns empty string if no files found.

## Details

The function attempts to extract document titles from file metadata:

- **DOCX files**: Extracts title from document properties (requires
  `officer` package)

- **PPTX files**: Extracts title from presentation properties (requires
  `officer` package)

- **PDF files**: Extracts title from PDF metadata (requires `pdftools`
  package)

If title extraction fails or the file type is unsupported, the filename
(without extension) is used as the link text.

The function preserves the order of files as returned by
[`fs::dir_ls()`](https://fs.r-lib.org/reference/dir_ls.html), which
typically sorts alphabetically.

## Optional Packages

The `pdftools` package is optional (in Suggests) and only needed for PDF
title extraction.

## Examples

``` r
# A folder with two Word reports, one of them in a subfolder, and a note
folder <- tempfile("reports")
dir.create(file.path(folder, "archive"), recursive = TRUE)
save_report <- function(title, path) {
  doc <- officer::set_doc_properties(officer::read_docx(), title = title)
  invisible(print(doc, target = path))
}
save_report("Annual report 2025", file.path(folder, "report_2025.docx"))
save_report("Annual report 2024", file.path(folder, "archive", "report_2024.docx"))
writeLines("Draft", file.path(folder, "notes.txt"))

# Links to the Word files, with their titles as link texts
cat(make_file_links(folder = folder, pattern = "\\.docx$"))
#> -    [Annual report 2025](report_2025.docx)

# A numbered list, also of the files in subfolders
cat(make_file_links(
  folder = folder,
  pattern = "\\.docx$",
  bullet_style = "1.",
  recurse = TRUE
))
#> 1.   [Annual report 2024](archive/report_2024.docx)
#> 2.   [Annual report 2025](report_2025.docx)

# All files: the note has no title, so its file name is used
cat(make_file_links(folder = folder))
#> -    [notes (TXT)](notes.txt)
#> -    [Annual report 2025 (DOCX)](report_2025.docx)

unlink(folder, recursive = TRUE)
```
