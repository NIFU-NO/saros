#' Convert List of Tables to Quarto Tabset
#'
#' @description
#' Creates a Quarto tabset from a named list of data frames, rendering each
#' as a table in its own tab. Designed to be called within a
#' Quarto document code chunk with `results='asis'`.
#'
#' @param tbl_list A named list of data frames. Names become tab labels. A
#'   single data frame, which is what [makeme()] returns for one crowd, is an
#'   error, and so is an element without a name. An empty data frame, which
#'   is what [makeme()] returns when no crowd has anything to show, prints
#'   nothing.
#' @param table_fn A function that converts a data frame to a printable
#'   table object. Defaults to [knitr::kable()]. Other options include
#'   [gt::gt()], `tinytable::tt`, etc. Can be set globally via
#'   `global_settings_set(new = list(table_fn = gt::gt), fn_name = "crowd_tables_as_tabset")`.
#' @param pagebreak Character. Controls page break insertion between tables:
#'   - `"never"` (default): Never insert page breaks
#'   - `"auto"`: Insert page breaks for non-HTML/non-Typst formats only
#'   - `"always"`: Always insert page breaks between tables
#'
#' @return Called for its side effects (printing tabset markdown and tables).
#'   Returns `NULL` invisibly.
#'
#' @details
#' This function outputs raw Quarto markdown (level-5 headings) interleaved
#' with printed tables. The enclosing chunk should use the Quarto
#' `tabset` panel layout and `results: asis`.
#'
#' @seealso [crowd_plots_as_tabset()] for the plot equivalent.
#'
#' @export
#'
#' @examples
#' if (requireNamespace("knitr", quietly = TRUE)) {
#'   tbls <- makeme(
#'     data = ex_survey,
#'     dep = b_1:b_3,
#'     type = "cat_table_html",
#'     crowd = c("target", "others"),
#'     mesos_var = "f_uni",
#'     mesos_group = "Uni of A"
#'   )
#'   # In a Quarto chunk this markdown becomes a tab for each crowd
#'   crowd_tables_as_tabset(tbls)
#'
#'   # Any function that makes a printable table from a data frame
#'   crowd_tables_as_tabset(
#'     tbls,
#'     table_fn = function(x) knitr::kable(x, format = "simple")
#'   )
#' }
crowd_tables_as_tabset <- function(
  tbl_list,
  table_fn = knitr::kable,
  pagebreak = c("never", "auto", "always")
) {
  args <-
    check_options(
      call = match.call(),
      defaults_env = global_settings_get(fn_name = "crowd_tables_as_tabset"),
      default_values = formals(crowd_tables_as_tabset)
    )

  pagebreak <- match.arg(args$pagebreak, choices = c("never", "auto", "always"))
  insert_pagebreak <- switch(pagebreak,
    auto = !is_html_output_or_officer(),
    always = TRUE,
    never = FALSE
  )
  # A single table looped as a list gave one tab per column, and a list
  # without names printed nothing (#650)
  check_not_single_output(tbl_list)
  if (!is.list(tbl_list)) {
    cli::cli_abort(
      "{.arg tbl_list} must be a list, not {.obj_type_friendly {tbl_list}}."
    )
  }
  check_all_named(tbl_list)

  # By position: by name, a name that occurs twice gave the first table
  # under both headings
  table_names <- names(tbl_list)
  for (i in seq_along(tbl_list)) {
    if (insert_pagebreak && i > 1) {
      cat("\\newpage\n\n")
    }
    cat(sprintf("##### %s\n", table_names[i]))
    print(args$table_fn(tbl_list[[i]]))
  }
  invisible(NULL)
}
