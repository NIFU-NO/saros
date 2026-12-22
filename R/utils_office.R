use_docx <- function(docx_template = NULL) {
  if (!is.null(docx_template)) {
    if (
      is.character(docx_template) &&
        length(docx_template) == 1L &&
        file.exists(docx_template)
    ) {
      officer::read_docx(path = docx_template)
    } else {
      docx_template
    }
  } else {
    officer::read_docx()
  }
}


get_docx_dims <- function(docx_file) {
  docx_dims <- officer::docx_dim(docx_file)
  docx_dims <- c(
    w = docx_dims$page[["width"]] -
      docx_dims$margins[["left"]] -
      docx_dims$margins[["right"]],
    h = docx_dims$page[["height"]] -
      docx_dims$margins[["top"]] -
      docx_dims$margins[["bottom"]]
  )
}


#' Return a Chart or Table of a Word Type, or Write It to a Word Document
#'
#' Internal helper of the Word types of [makeme()] (#735). Without
#' `docx_path`, it returns the object. With `docx_path`, it adds the object to
#' a Word document from `docx_template`, writes the document there, and
#' returns the object invisibly.
#'
#' @param object The chart, figure or table.
#' @param dots The arguments of the `make_content()` method.
#' @param add A function of the document and `object` that adds the object to
#'   the document, or `NULL` for a document without it.
#'
#' @return `object`, invisibly when it was written.
#'
#' @keywords internal
docx_output <- function(object, dots, add = NULL) {
  path <- dots[["docx_path"]]
  if (is.null(path)) {
    return(object)
  }
  doc <- use_docx(docx_template = dots$docx_template)
  if (!is.null(add)) {
    doc <- add(doc, object)
  }
  safe_file_write(print(doc, target = path), path = path)
  invisible(object)
}

#' The Word Document of a Crowd
#'
#' With several crowds, [makeme()] writes a Word document for each, named
#' after `docx_path` and the crowd (#735).
#'
#' @param path The `docx_path` of [makeme()].
#' @param crowd The crowd, such as `"target"`.
#'
#' @return The path, with `_<crowd>` before the extension.
#'
#' @keywords internal
docx_crowd_path <- function(path, crowd) {
  ext <- fs::path_ext(path)
  if (!nzchar(ext)) {
    return(paste0(path, "_", crowd))
  }
  paste0(fs::path_ext_remove(path), "_", crowd, ".", ext)
}


#' Stop at the Word Arguments Removed in saros 2.0.0
#'
#' `makeme(path = , docx_return_object = )` became `docx_path` (#735).
#'
#' @param dots_names The names in `...` of the call of [makeme()].
#' @param settings_names The names of the settings of [makeme()], from
#'   [global_settings_get()].
#' @param call The environment of the call, for the error.
#'
#' @return `NULL`, invisibly, or an error.
#'
#' @keywords internal
check_removed_docx_args <- function(
  dots_names,
  settings_names,
  call = rlang::caller_env()
) {
  removed <- c("path", "docx_return_object")
  in_call <- intersect(removed, dots_names)
  in_settings <- setdiff(intersect(removed, settings_names), in_call)
  found <- c(in_call, in_settings)
  if (length(found) == 0) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "x" = "{.arg {found}} {cli::qty(found)}{?is not an argument/are not arguments} of {.fn makeme} since saros 2.0.0. {.arg docx_path} replaced {cli::qty(found)}{?it/them}.",
      "i" = "{.code docx_path = NULL}, the default, returns the chart or table, as {.code docx_return_object = TRUE} did. A path also writes it to a Word document there, as {.arg path} did with {.code docx_return_object = FALSE}.",
      "i" = if (length(in_settings) > 0) {
        "{.arg {in_settings}} {cli::qty(in_settings)}{?is/are} set with {.fn global_settings_set}. Remove {cli::qty(in_settings)}{?it/them} with {.code global_settings_set(list({in_settings[1]} = NULL), null_deletes = TRUE)}."
      },
      "i" = "Code written for saros 1.x runs with saros 1.x, installed with {.code pak::pak(\"NIFU-NO/saros@v1\")}."
    ),
    call = call
  )
}

#' The Height of a Word Chart, in Inches
#'
#' `makeme(plot_height = )` is in centimetres, and officer and mschart take
#' inches (#758). `NULL` is the height of the text area of a page of `doc`.
#'
#' @param plot_height The `plot_height` of [makeme()], in centimetres, or
#'   `NULL`.
#' @param doc The rdocx document the chart goes into.
#'
#' @return The height in inches.
#'
#' @keywords internal
docx_plot_height <- function(plot_height, doc) {
  if (is.null(plot_height)) {
    return(get_docx_dims(doc)[["h"]])
  }
  plot_height / 2.54
}
