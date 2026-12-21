#' Retrieve the dep label prefix from a saros output object
#'
#' Retrieves the `"dep_label_prefix"` attribute that saros attaches to every
#' object returned by [makeme()] / `make_content.*()`. This is the main
#' question text — the shared label prefix of all dependent variables used to
#' produce the object.
#'
#' Storage location by class:
#' - **ggplot / gg** and **ms_barchart**: attribute is stored on `obj$data`
#'   (when `obj$data` is a data.frame) so that it survives further `+`
#'   operations. This function reads from `obj$data` first for both classes.
#' - **data.frame and other objects**: attribute stored directly on `obj`.
#'
#' @param obj Any object returned by [makeme()] or a `make_content.*()` method
#'   (ggplot, data.frame, mschart, rdocx), or `NULL`. Anything else is an
#'   error.
#'
#' @return A character scalar: the dep label prefix if present and non-empty,
#'   otherwise `""`.
#'
#' @export
#' @examples
#' p <- makeme(data = ex_survey, dep = b_1:b_3)
#' get_dep_label_prefix(p)
get_dep_label_prefix <- function(obj) {
  # Anything else used to give "" (#710)
  check_arg(obj, validate_makeme_plot_rule())
  # rlang::is_string() rejects NA_character_ and multi-element attributes;
  # nzchar(NA) is TRUE, so a bare nzchar() check would leak NA to the caller.
  is_valid <- function(x) rlang::is_string(x) && nzchar(x)
  # For ggplots and mschart, check $data first
  if (
    (inherits(obj, "gg") || inherits(obj, "ms_barchart")) &&
      is.data.frame(obj$data)
  ) {
    val <- attr(obj$data, "dep_label_prefix", exact = TRUE)
    if (is_valid(val)) return(val)
  }
  # Fallback: check the object itself (data.frame, or ggplot with waiver $data)
  val <- attr(obj, "dep_label_prefix", exact = TRUE)
  if (is_valid(val)) val else ""
}
