#' Process Independent Variable Factor Levels
#'
#' Reverses factor levels for independent variables, but only for unordered factors.
#' Preserves the natural ordering of ordered factors.
#'
#' @param data Data frame containing the data
#' @param indep Character string naming the independent variable (or NULL)
#'
#' @return Modified data frame with reversed factor levels for unordered factors
#'
#' @keywords internal
process_indep_factor_levels <- function(data, indep = NULL) {
  if (length(indep) > 0) {
    # Only reverse unordered factors, preserve ordered factor levels
    if (!is.ordered(data[[indep]])) {
      data[[indep]] <- forcats::fct_rev(data[[indep]])
    }
  }
  data
}
