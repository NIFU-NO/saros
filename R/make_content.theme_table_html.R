#' @export
make_content.theme_table_html <- function(...) {
  dots <- rlang::list2(...)
  summary <- dots$data_summary
  share <- identical(dots$theme_score, "share")
  tr <- dots$translations
  out <- dplyr::tibble(
    theme = summary$.theme,
    score = theme_score_value(summary$.score, share, dots$digits),
    n = as.integer(summary$.n)
  )
  names(out) <- c(
    tr$table_heading_theme,
    if (share) tr$table_heading_share else tr$table_heading_mean,
    tr$table_heading_n
  )
  out
}

#' The Score of a Theme as Shown
#'
#' @param score The scores from [summarize_theme_data()].
#' @param share Whether they are shares, shown in percent.
#' @param digits The decimal places.
#'
#' @return The scores, in percent for a share, rounded.
#'
#' @keywords internal
theme_score_value <- function(score, share, digits) {
  round(if (isTRUE(share)) score * 100 else score, digits)
}
