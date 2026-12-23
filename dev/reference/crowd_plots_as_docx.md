# Write Plots to Word Document (DOCX)

High-level function to write a list of mschart plots, or of ggplot2
figures, directly to a Word document file, with optional section
headings and chart labels. Simplifies the workflow for generating DOCX
reports from Quarto/RMarkdown by handling all officer boilerplate
internally.

## Usage

``` r
crowd_plots_as_docx(
  plot_list,
  path,
  docx_template = NULL,
  heading_style = "heading 2",
  prefix_style = "Normal",
  add_dep_label_prefix = TRUE,
  chart_width = NULL,
  chart_height = NULL,
  extract_metadata = TRUE,
  plot_width = NULL,
  plot_height = NULL
)
```

## Arguments

- plot_list:

  Either:

  - A named list of mschart objects (from
    `makeme(..., type = "cat_plot_docx")`) or of ggplot2 figures (from
    `type = "int_plot_docx"`), which are inserted as pictures

  - A `saros_officer_plots` object (from
    [`crowd_plots_as_officer()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_officer.md))

- path:

  Character. File path where the DOCX should be saved (e.g.,
  `"output.docx"`).

- docx_template:

  Optional template passed to saros' internal `use_docx()` helper. Can
  be a file path string, `NULL` for default template, or FALSE to skip
  template.

- heading_style:

  Character. officer paragraph style for section headings (plot names).
  Default is `"heading 2"`.

- prefix_style:

  Character. officer paragraph style for prefix text (main question
  labels). Default is `"Normal"`. Only used when
  `add_dep_label_prefix = TRUE`.

- add_dep_label_prefix:

  Logical. If `TRUE` (default), adds the main question text (from
  [`get_dep_label_prefix()`](https://nifu-no.github.io/saros/dev/reference/get_dep_label_prefix.md))
  as a paragraph before each chart.

- chart_width, chart_height:

  Removed in saros 2.0.0, and stop with an error: they were in inches.
  Use `plot_width` and `plot_height`, in centimetres.

- extract_metadata:

  Logical. If `TRUE` (default), automatically extracts metadata from
  plots using
  [`crowd_plots_as_officer()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_officer.md)
  when `plot_list` is a plain list. Ignored if `plot_list` is already a
  `saros_officer_plots` object.

- plot_width, plot_height:

  Numeric or `NULL`. The width and the height of each chart, in
  centimetres, as `plot_height` in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
  With `NULL` (default), the width or the height of the text area of a
  page of `docx_template`.

## Value

Invisible file path to the created DOCX file.

## Details

This function provides a simple, single-call interface for writing Word
documents from saros plots, ideal for Quarto workflows where you want:

- **One QMD file → One DOCX file** (no chapter merging)

- **Minimal code in .qmd chunks** (just
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md) +
  `crowd_plots_as_docx()`)

- **Automatic layout handling** (page dimensions, chart sizing, heading
  styles)

**Typical Workflow:**

1.  Generate mschart objects with
    `makeme(..., type = "cat_plot_docx", crowd = ...)`, or box plots
    with `type = "int_plot_docx"`

2.  Call `crowd_plots_as_docx(plots, path = "report.docx")` to write the
    file

**Empty Plot Lists:** If `plot_list` contains no valid mschart objects
or ggplot2 figures, the function:

- Issues a warning via
  [`cli::cli_warn()`](https://cli.r-lib.org/reference/cli_abort.html)

- Creates an empty DOCX file at the specified path

- Returns the path invisibly

## See also

- [`crowd_plots_as_officer()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_officer.md)
  for obtaining a structured plot object

- [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  for the Quarto/HTML equivalent

- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  for creating plots with crowd parameter

- [`officer::read_docx()`](https://davidgohel.github.io/officer/reference/read_docx.html)
  for manual DOCX assembly

## Examples

``` r
# Generate mschart objects for Word
plots <- makeme(
  data = ex_survey,
  dep = b_1:b_3,
  crowd = c("target", "others"),
  mesos_var = "f_uni",
  mesos_group = "Uni of A",
  type = "cat_plot_docx"
)

# Write directly to a Word file
path <- crowd_plots_as_docx(plots, path = tempfile(fileext = ".docx"))
file.exists(path)
#> [1] TRUE

# Other styles of the template (here officer's default) and chart size
crowd_plots_as_docx(
  plots,
  path = tempfile(fileext = ".docx"),
  heading_style = "heading 1",
  prefix_style = "centered",
  plot_width = 15,
  plot_height = 10
)

# Without prefix labels
crowd_plots_as_docx(
  plots,
  path = tempfile(fileext = ".docx"),
  add_dep_label_prefix = FALSE
)
```
