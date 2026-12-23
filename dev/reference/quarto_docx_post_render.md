# Quarto Post-Render: Repair Tables in Word Files

A post-render function for Quarto projects that repairs how Word shows
the tables of rendered `.docx` files. In Word, Quarto puts each table
with a `tbl-` label in a table of its own, with one cell for the caption
and the table. That has three effects, which this function undoes:

- **Columns that do not fit their contents.** The width of the outer
  table is fixed, so Word gives the inner table equal or minimal
  columns.

- **Centred columns.** Quarto centres every cell, also in columns that
  are to be left-aligned or right-aligned.

- **A file that Word wants to repair.** A cell must end with a
  paragraph, and one that ends with a table from gt, flextable or
  tinytable does not.

## Usage

``` r
quarto_docx_post_render(
  output_files = strsplit(Sys.getenv("QUARTO_PROJECT_OUTPUT_FILES"), "\n")[[1L]]
)
```

## Arguments

- output_files:

  Character vector of output file paths from Quarto. Defaults to the
  `QUARTO_PROJECT_OUTPUT_FILES` environment variable (newline-separated
  paths set by Quarto during project render). If that variable is empty,
  falls back to reading from stdin as provided by Quarto's post-render
  hook. Files other than `.docx` are ignored.

## Value

The paths of the files that were changed, invisibly. Called for its side
effect.

## Details

To use as a Quarto post-render script, add to `_quarto.yml`:

    project:
      post-render:
        - Rscript -e "saros::quarto_docx_post_render()"

The quotes around the code must be double quotes. With single quotes, R
on Windows gets them as part of the code, and does nothing.

Put it before a step that makes PDF files from the Word files. Quarto
runs the steps after rendering a project, not after rendering a single
document outside one; call the function with the path of the file there.

Only the text of the document is rewritten, and only when there is
something to repair. A file without such tables, or one repaired before,
is left as it is. A file that cannot be read or written, as when it is
open in Word, gives a warning, and the others are still repaired.

**What it does not do.** Fonts, sizes, bold headings and the placing of
the table on the page come from the package that makes the table, or
from the style named "Table" in the Word file given to Quarto as
`reference-doc`. Tables made with
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html) follow that
style. Tables made with `gt::gt()` set a font and a size of their own.

Tables side by side, with `layout-ncol`, keep the widths that Quarto
gives them.

## See also

[`quarto_pdf_post_render()`](https://nifu-no.github.io/saros/dev/reference/quarto_pdf_post_render.md)
for PDF files.

## Examples

``` r
# Quarto calls it after rendering a project. Here, a rendered folder is
# made by hand, with a Word file without tables, which is left as it is.
site <- tempfile("site")
dir.create(site)
docx_file <- file.path(site, "report.docx")
invisible(print(officer::read_docx(), target = docx_file))

changed <- quarto_docx_post_render(docx_file)
changed
#> character(0)

unlink(site, recursive = TRUE)
```
