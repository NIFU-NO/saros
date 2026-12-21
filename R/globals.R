utils::globalVariables(names = c(".", ".data", ".env"))


#' Get Valid Data Labels for Figures and Tables
#'
#' @return Character vector
#' @export
#'
#' @examples
#' get_data_label_opts()
#'
#' # Each is a value of `data_label` in makeme()
#' makeme(
#'   data = ex_survey,
#'   dep = b_1:b_3,
#'   type = "cat_table_html",
#'   data_label = "count"
#' )
get_data_label_opts <- function() {
  .saros.env$data_label_opts
}
