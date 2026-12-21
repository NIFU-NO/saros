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
