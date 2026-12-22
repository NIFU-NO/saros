#' @export
make_content.cat_table_docx <-
  function(...) {
    dots <- rlang::list2(...)

    # Call HTML version to get data.frame
    df <- make_content.cat_table_html(...)

    # An empty table, with `docx_path` an empty Word document (#735)
    if (nrow(df) == 0) {
      return(docx_output(data.frame(), dots))
    }

    # The table, written to a Word document with `docx_path` (#735)
    docx_output(df, dots, function(doc, table) {
      officer::body_add_table(doc, table)
    })
  }
