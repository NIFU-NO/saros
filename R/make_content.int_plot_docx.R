#' @export
make_content.int_plot_docx <-
  function(...) {
    dots <- rlang::list2(...)

    # The figure of int_plot_html, drawn by R and put in the Word document as
    # a picture (#717). A box plot of Word's own, mschart::ms_boxplotchart(),
    # computes its boxes from the answers and stores each of them in the
    # document, the answers that #715 keeps out of the figure's download.
    p <- make_content.int_plot_html(...)

    # The figure, for crowd_plots_as_docx() and officer::body_add_gg(), or
    # written to a Word document with `docx_path` (#735)
    docx_output(p, dots, function(doc, figure) {
      officer::body_add_gg(
        x = doc,
        value = figure,
        width = get_docx_dims(doc)[["w"]],
        height = docx_plot_height(dots[["plot_height"]], doc)
      )
    })
  }
