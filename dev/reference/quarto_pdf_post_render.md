# Quarto Post-Render: Enrich PDF Files with DOCX Titles

A post-render function for Quarto projects that processes rendered PDF
output files. For each PDF, it checks if a corresponding DOCX file with
the same base name exists, extracts the title from the DOCX document
properties, sets it as the PDF metadata title, and updates the link text
in the accompanying `index.html`.

## Usage

``` r
quarto_pdf_post_render(
  output_files = strsplit(Sys.getenv("QUARTO_PROJECT_OUTPUT_FILES"), "\n")[[1L]]
)
```

## Arguments

- output_files:

  Character vector of output file paths from Quarto. Defaults to the
  `QUARTO_PROJECT_OUTPUT_FILES` environment variable (newline-separated
  paths set by Quarto during project render). If that variable is empty,
  falls back to reading from stdin as provided by Quarto's post-render
  hook.

## Value

Invisible `NULL`. Called for side effects.

## Details

To use as a Quarto post-render script, add to `_quarto.yml`:

    project:
      post-render:
        - Rscript -e "saros::quarto_pdf_post_render()"

The quotes around the code must be double quotes. With single quotes, R
on Windows gets them as part of the code, and does nothing.

**Processing steps for each `.pdf` file:**

1.  Checks if a `.docx` with the same base name exists in the same
    directory

2.  Extracts the title from the DOCX document properties (via `officer`)

3.  Sets the extracted title as the PDF file's metadata title (requires
    Ghostscript)

4.  Locates `index.html` in the same directory as the PDF

5.  Replaces the `<a>` link text for that PDF with the extracted title

## System Requirements

Setting PDF metadata title requires Ghostscript to be installed and
available on the system PATH:

- **Linux/macOS**: `gs`

- **Windows**: `gswin64c` or `gswin32c`

If Ghostscript is not found, a warning is issued and only the HTML link
text update is performed.

## See also

[`extract_docx_title()`](https://nifu-no.github.io/saros/dev/reference/extract_docx_title.md)
for the DOCX title extraction logic, and
[`quarto_docx_post_render()`](https://nifu-no.github.io/saros/dev/reference/quarto_docx_post_render.md)
for the tables of Word files.

## Examples

``` r
# Quarto calls it after rendering a project. Here, a rendered folder is
# made by hand: a PDF, the Word file with the same name and its title,
# and the index.html that links to the PDF.
site <- tempfile("site")
dir.create(site)
pdf_file <- file.path(site, "report.pdf")
grDevices::pdf(pdf_file)
plot.new()
invisible(grDevices::dev.off())
doc <- officer::set_doc_properties(officer::read_docx(), title = "Annual report")
invisible(print(doc, target = file.path(site, "report.docx")))
writeLines('<a href="report.pdf">report.pdf</a>', file.path(site, "index.html"))

# The link text becomes the title. With Ghostscript the title is set in
# the PDF too; without it, there is a warning.
quarto_pdf_post_render(pdf_file)
#> Processing report.pdf with title "Annual report"
#> Set PDF title for report.pdf
#> Updated link text in index.html for report.pdf
readLines(file.path(site, "index.html"))
#> [1] "<a href=\"report.pdf\">Annual report (PDF)</a>"

unlink(site, recursive = TRUE)
```
