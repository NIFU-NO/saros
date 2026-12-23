#' Write Plots to Word Document (DOCX)
#'
#' @description
#' High-level function to write a list of mschart plots, or of ggplot2
#' figures, directly to a Word document file, with optional section headings and chart labels. Simplifies
#' the workflow for generating DOCX reports from Quarto/RMarkdown by handling
#' all officer boilerplate internally.
#'
#' @param plot_list Either:
#'   - A named list of mschart objects (from `makeme(..., type = "cat_plot_docx")`)
#'     or of ggplot2 figures (from `type = "int_plot_docx"`), which are inserted as pictures
#'   - A `saros_officer_plots` object (from [crowd_plots_as_officer()])
#' @param path Character. File path where the DOCX should be saved (e.g., `"output.docx"`).
#' @param docx_template Optional template passed to saros' internal `use_docx()` helper.
#'   Can be a file path string, `NULL` for default template, or FALSE to skip template.
#' @param heading_style Character. officer paragraph style for section headings (plot names).
#'   Default is `"heading 2"`.
#' @param prefix_style Character. officer paragraph style for prefix text (main question labels).
#'   Default is `"Normal"`. Only used when `add_dep_label_prefix = TRUE`.
#' @param add_dep_label_prefix Logical. If `TRUE` (default), adds the main question text
#'   (from [get_dep_label_prefix()]) as a paragraph before each chart.
#' @param chart_width,chart_height Removed in saros 2.0.0, and stop with an
#'   error: they were in inches. Use `plot_width` and `plot_height`, in
#'   centimetres.
#' @param extract_metadata Logical. If `TRUE` (default), automatically extracts metadata
#'   from plots using [crowd_plots_as_officer()] when `plot_list` is a plain list.
#'   Ignored if `plot_list` is already a `saros_officer_plots` object.
#' @param plot_width,plot_height Numeric or `NULL`. The width and the height of
#'   each chart, in centimetres, as `plot_height` in [makeme()]. With `NULL`
#'   (default), the width or the height of the text area of a page of
#'   `docx_template`.
#'
#' @return Invisible file path to the created DOCX file.
#'
#' @details
#' This function provides a simple, single-call interface for writing Word documents
#' from saros plots, ideal for Quarto workflows where you want:
#' - **One QMD file → One DOCX file** (no chapter merging)
#' - **Minimal code in .qmd chunks** (just `makeme()` + `crowd_plots_as_docx()`)
#' - **Automatic layout handling** (page dimensions, chart sizing, heading styles)
#'
#' **Typical Workflow:**
#' 1. Generate mschart objects with `makeme(..., type = "cat_plot_docx", crowd = ...)`,
#'    or box plots with `type = "int_plot_docx"`
#' 2. Call `crowd_plots_as_docx(plots, path = "report.docx")` to write the file
#'
#' **Empty Plot Lists:**
#' If `plot_list` contains no valid mschart objects or ggplot2 figures, the function:
#' - Issues a warning via `cli::cli_warn()`
#' - Creates an empty DOCX file at the specified path
#' - Returns the path invisibly
#'
#' @seealso
#' - [crowd_plots_as_officer()] for obtaining a structured plot object
#' - [crowd_plots_as_tabset()] for the Quarto/HTML equivalent
#' - [makeme()] for creating plots with crowd parameter
#' - [officer::read_docx()] for manual DOCX assembly
#'
#' @export
#'
#' @examples
#' # Generate mschart objects for Word
#' plots <- makeme(
#'   data = ex_survey,
#'   dep = b_1:b_3,
#'   crowd = c("target", "others"),
#'   mesos_var = "f_uni",
#'   mesos_group = "Uni of A",
#'   type = "cat_plot_docx"
#' )
#'
#' # Write directly to a Word file
#' path <- crowd_plots_as_docx(plots, path = tempfile(fileext = ".docx"))
#' file.exists(path)
#'
#' # Other styles of the template (here officer's default) and chart size
#' crowd_plots_as_docx(
#'   plots,
#'   path = tempfile(fileext = ".docx"),
#'   heading_style = "heading 1",
#'   prefix_style = "centered",
#'   plot_width = 15,
#'   plot_height = 10
#' )
#'
#' # Without prefix labels
#' crowd_plots_as_docx(
#'   plots,
#'   path = tempfile(fileext = ".docx"),
#'   add_dep_label_prefix = FALSE
#' )
crowd_plots_as_docx <- function(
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
) {
  # `chart_width` and `chart_height` were in inches. `plot_width` and
  # `plot_height` are in centimetres, as makeme(plot_height = ) since #758.
  # The old names stop, also by position, so that a size meant in inches is
  # never taken as centimetres (#769).
  removed <- c("chart_width", "chart_height")[
    c(!missing(chart_width), !missing(chart_height))
  ]
  if (length(removed) > 0) {
    cli::cli_abort(c(
      "x" = "{.arg {removed}} {cli::qty(removed)}{?is not an argument/are not arguments} of {.fn crowd_plots_as_docx} since saros 2.0.0.",
      "i" = "Use {.arg plot_width} and {.arg plot_height}, in centimetres: {.arg chart_width} and {.arg chart_height} were in inches, so multiply by 2.54.",
      "i" = "{.code NULL}, the default, is still the width or the height of the text area of a page.",
      "i" = "Code written for saros 1.x runs with saros 1.x, installed with {.code pak::pak(\"NIFU-NO/saros@v1\")}."
    ))
  }

  # Validate path
  if (!rlang::is_string(path)) {
    cli::cli_abort(
      "{.arg path} must be a single character string, not {.obj_type_friendly {path}}."
    )
  }

  # Validate styles
  if (!rlang::is_string(heading_style)) {
    cli::cli_abort(
      "{.arg heading_style} must be a single character string, not {.obj_type_friendly {heading_style}}."
    )
  }

  if (!rlang::is_string(prefix_style)) {
    cli::cli_abort(
      "{.arg prefix_style} must be a single character string, not {.obj_type_friendly {prefix_style}}."
    )
  }

  # Validate boolean flags
  if (!rlang::is_bool(add_dep_label_prefix)) {
    cli::cli_abort(
      "{.arg add_dep_label_prefix} must be TRUE or FALSE, not {.obj_type_friendly {add_dep_label_prefix}}."
    )
  }

  if (!rlang::is_bool(extract_metadata)) {
    cli::cli_abort(
      "{.arg extract_metadata} must be TRUE or FALSE, not {.obj_type_friendly {extract_metadata}}."
    )
  }

  # Validate chart dimensions (NULL or a positive number of centimetres)
  check_arg(plot_width, validate_double_rule(min = 0, null_allowed = TRUE))
  check_arg(plot_height, validate_double_rule(min = 0, null_allowed = TRUE))

  # Convert plot_list to saros_officer_plots if needed
  if (!inherits(plot_list, "saros_officer_plots")) {
    plot_list <- crowd_plots_as_officer(
      plot_list,
      extract_metadata = extract_metadata
    )
  }

  # Handle empty plot list
  if (plot_list$n_plots == 0) {
    cli::cli_warn(
      "No valid plots to insert. Creating empty DOCX file at {.file {path}}."
    )
    doc <- use_docx(docx_template = docx_template)
    safe_file_write(print(doc, target = path), path = path)
    return(invisible(path))
  }

  # Initialize document
  doc <- use_docx(docx_template = docx_template)

  # The size in inches, which officer and mschart take, from centimetres or
  # the text area of the page
  chart_width <- if (is.null(plot_width)) {
    get_docx_dims(doc)[["w"]]
  } else {
    plot_width / 2.54
  }
  chart_height <- docx_plot_height(plot_height, doc)

  # Assemble document
  for (plot_name in names(plot_list$plots)) {
    # Add heading
    doc <- officer::body_add_par(doc, value = plot_name, style = heading_style)

    # Add prefix text if requested and metadata exists
    if (add_dep_label_prefix && !is.null(plot_list$metadata)) {
      prefix_text <- plot_list$metadata[[plot_name]]$dep_label_prefix
      if (!is.null(prefix_text) && nzchar(prefix_text)) {
        doc <- officer::body_add_par(
          doc,
          value = prefix_text,
          style = prefix_style
        )
      }
    }

    # Add chart. A ggplot2 figure, from int_plot_docx, is a picture (#717).
    plot <- plot_list$plots[[plot_name]]
    if (ggplot2::is_ggplot(plot)) {
      doc <- officer::body_add_gg(
        doc,
        value = plot,
        width = chart_width,
        height = chart_height
      )
    } else {
      doc <- mschart::body_add_chart(
        doc,
        chart = plot,
        width = chart_width,
        height = chart_height
      )
    }
  }

  # Write file
  safe_file_write(print(doc, target = path), path = path)

  invisible(path)
}
