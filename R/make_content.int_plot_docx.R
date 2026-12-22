#' @export
make_content.int_plot_docx <-
  function(...) {
    dots <- rlang::list2(...)

    # The figure of int_plot_html, drawn by R and put in the Word document as
    # a picture (#717). A box plot of Word's own, mschart::ms_boxplotchart(),
    # computes its boxes from the answers and stores each of them in the
    # document, the answers that #715 keeps out of the figure's download.
    p <- make_content.int_plot_html(...)

    # Return the ggplot directly if requested, for crowd_plots_as_docx() and
    # officer::body_add_gg()
    if (isTRUE(dots$docx_return_object)) {
      return(p)
    }

    docx_file <- use_docx(docx_template = dots$docx_template)

    docx_dims <-
      get_docx_dims(docx_file)

    docx_file <-
      officer::body_add_gg(
        x = docx_file,
        value = p,
        width = docx_dims[["w"]],
        height = dots$plot_height
      )

    if (!is.null(dots$path)) safe_file_write(print(docx_file, target = dots$path), path = dots$path) else docx_file
  }
