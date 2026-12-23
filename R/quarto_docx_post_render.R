#' Quarto Post-Render: Repair Tables in Word Files
#'
#' @description
#' A post-render function for Quarto projects that repairs how Word shows the
#' tables of rendered `.docx` files. In Word, Quarto puts each table with a
#' `tbl-` label in a table of its own, with one cell for the caption and the
#' table. That has three effects, which this function undoes:
#'
#' * **Columns that do not fit their contents.** The width of the outer table
#'   is fixed, so Word gives the inner table equal or minimal columns.
#' * **Centred columns.** Quarto centres every cell, also in columns that are
#'   to be left-aligned or right-aligned.
#' * **A file that Word wants to repair.** A cell must end with a paragraph,
#'   and one that ends with a table from gt, flextable or tinytable does not.
#'
#' @param output_files Character vector of output file paths from Quarto.
#'   Defaults to the `QUARTO_PROJECT_OUTPUT_FILES` environment variable
#'   (newline-separated paths set by Quarto during project render). If
#'   that variable is empty, falls back to reading from stdin as provided
#'   by Quarto's post-render hook. Files other than `.docx` are ignored.
#'
#' @return The paths of the files that were changed, invisibly. Called for its
#'   side effect.
#'
#' @details
#' To use as a Quarto post-render script, add to `_quarto.yml`:
#'
#' ```yaml
#' project:
#'   post-render:
#'     - Rscript -e "saros::quarto_docx_post_render()"
#' ```
#'
#' The quotes around the code must be double quotes. With single quotes, R on
#' Windows gets them as part of the code, and does nothing.
#'
#' Put it before a step that makes PDF files from the Word files. Quarto runs
#' the steps after rendering a project, not after rendering a single document
#' outside one; call the function with the path of the file there.
#'
#' Only the text of the document is rewritten, and only when there is
#' something to repair. A file without such tables, or one repaired before, is
#' left as it is. A file that cannot be read or written, as when it is open
#' in Word, gives a warning, and the others are still repaired.
#'
#' **What it does not do.** Fonts, sizes, bold headings and the placing of the
#' table on the page come from the package that makes the table, or from the
#' style named "Table" in the Word file given to Quarto as `reference-doc`.
#' Tables made with `knitr::kable()` follow that style. Tables made with
#' `gt::gt()` set a font and a size of their own.
#'
#' Tables side by side, with `layout-ncol`, keep the widths that Quarto gives
#' them.
#'
#' @seealso [quarto_pdf_post_render()] for PDF files.
#'
#' @export
#' @examples
#' # Quarto calls it after rendering a project. Here, a rendered folder is
#' # made by hand, with a Word file without tables, which is left as it is.
#' site <- tempfile("site")
#' dir.create(site)
#' docx_file <- file.path(site, "report.docx")
#' invisible(print(officer::read_docx(), target = docx_file))
#'
#' changed <- quarto_docx_post_render(docx_file)
#' changed
#'
#' unlink(site, recursive = TRUE)
quarto_docx_post_render <- function(
  output_files = strsplit(
    Sys.getenv("QUARTO_PROJECT_OUTPUT_FILES"),
    "\n"
  )[[1L]]
) {
  if (!is.character(output_files) || anyNA(output_files)) {
    cli::cli_abort(
      "{.arg output_files} must be paths, not {.obj_type_friendly {output_files}}."
    )
  }
  output_files <- quarto_output_files(output_files, "quarto_docx_post_render")
  docx_files <- output_files[
    grepl("\\.docx$", output_files, ignore.case = TRUE)
  ]
  if (length(docx_files) == 0L) {
    cli::cli_inform("No Word files found in Quarto output.")
    return(invisible(character()))
  }

  changed <- vapply(
    docx_files,
    function(path) {
      tryCatch(
        repair_docx_tables(path),
        error = function(e) {
          cli::cli_warn(c(
            "The tables of {.path {path}} were not repaired.",
            "x" = "{conditionMessage(e)}"
          ))
          FALSE
        }
      )
    },
    logical(1)
  )
  changed <- docx_files[changed]
  if (length(changed) > 0L) {
    cli::cli_inform("Repaired the tables of {.path {basename(changed)}}.")
  }
  invisible(changed)
}


#' Output Files of a Quarto Render
#'
#' Internal helper for the post-render functions. Returns the paths, or those
#' Quarto writes to stdin when there are none.
#'
#' @param output_files Character vector of paths, possibly empty.
#' @param fn Name of the function that asks, for the message.
#' @return Character vector of paths, empty when none are found.
#' @keywords internal
quarto_output_files <- function(output_files, fn) {
  if (length(output_files) > 0L && !all(output_files == "")) {
    return(output_files)
  }
  # Avoid blocking on stdin in interactive / TTY contexts where Quarto
  # is not piping output file paths.
  if (interactive() || isatty(stdin())) {
    cli::cli_inform(c(
      "No Quarto output files were detected from the environment or stdin.",
      "i" = "When calling {.fn {fn}} interactively,",
      "i" = "please provide {.arg output_files} explicitly."
    ))
    return(character())
  }
  read_quarto_post_render_input()
}


#' Repair the Tables of a Word File
#'
#' Internal helper for [quarto_docx_post_render()]. Replaces the file when
#' [repair_table_floats()] changed its document.
#'
#' @param path Path to the `.docx` file.
#' @return `TRUE` if the file was changed, `FALSE` if not.
#' @keywords internal
repair_docx_tables <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort("The file does not exist.")
  }
  folder <- tempfile("docx_")
  new_file <- tempfile(fileext = ".docx")
  on.exit(unlink(c(folder, new_file), recursive = TRUE), add = TRUE)

  # Only word/document.xml is rewritten. Printing with officer would also
  # write the user's name into the properties of the document.
  officer::unpack_folder(path, folder)
  document <- file.path(folder, "word", "document.xml")
  if (!file.exists(document)) {
    cli::cli_abort("It is not a Word document.")
  }
  # No options: the default drops blank text, such as the space between two
  # words of different formatting
  xml <- xml2::read_xml(document, options = character())
  if (repair_table_floats(xml) == 0L) {
    return(FALSE)
  }
  xml2::write_xml(xml, document, options = "as_xml")
  officer::pack_folder(folder, new_file)
  # The warning says why, e.g. that permission was denied
  copied <- tryCatch(
    file.copy(new_file, path, overwrite = TRUE),
    warning = function(w) cli::cli_abort(conditionMessage(w), call = NULL)
  )
  if (!isTRUE(copied)) {
    cli::cli_abort("The file cannot be written. Is it open in Word?")
  }
  TRUE
}


#' Repair the Tables in the XML of a Word Document
#'
#' Internal helper for [quarto_docx_post_render()] (#362). Quarto writes a
#' table with a label as a table with one cell and a fixed layout, in the
#' style "Table", which holds the caption and the table itself.
#'
#' @param xml The document, from [xml2::read_xml()]. Changed in place.
#' @return The number of changes, 0 when there was nothing to repair.
#' @keywords internal
repair_table_floats <- function(xml) {
  ns <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  find <- function(x, xpath) xml2::xml_find_all(x, xpath, ns = ns)
  n <- 0L

  # A cell must end with a paragraph (quarto-dev/quarto-cli#7151). This holds
  # for every cell, such as that of a callout.
  cells <- find(
    xml,
    "//w:tc[*[self::w:p or self::w:tbl or self::w:sdt][last()][self::w:tbl]]"
  )
  for (cell in cells) {
    xml2::xml_add_child(cell, "w:p")
    n <- n + 1L
  }

  # The one-cell tables of Quarto that hold a table. Their fixed layout is
  # removed last, so that a document already repaired has none.
  wrappers <- find(
    xml,
    paste0(
      "//w:tbl[w:tblPr/w:tblStyle/@w:val = 'Table'",
      " and w:tblPr/w:tblLayout/@w:type = 'fixed'",
      " and count(w:tr) = 1 and count(w:tr/w:tc) = 1 and w:tr/w:tc/w:tbl]"
    )
  )
  for (wrapper in wrappers) {
    # Quarto adds a centring after the alignment that Pandoc gave the
    # paragraph, if any (quarto-dev/quarto-cli#8970). "Compact" is the style
    # Pandoc gives the paragraphs in the cells of its own tables; those of
    # other packages have an alignment of their own, which stays.
    centred <- find(
      wrapper,
      paste0(
        "./w:tr/w:tc/w:tbl/w:tr/w:tc/w:p/w:pPr[w:pStyle/@w:val = 'Compact']",
        "/w:jc[last()][@w:val = 'center']"
      )
    )
    xml2::xml_remove(centred)
    # Without the fixed layout, Word fits the columns to their contents
    xml2::xml_remove(find(wrapper, "./w:tblPr/w:tblLayout"))
    n <- n + 1L
  }
  n
}
