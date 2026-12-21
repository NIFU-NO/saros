#' The Columns of a Summary
#'
#' The one list of the columns of the summary that `crosstable()` returns and
#' that the figures and tables are made from (#714). In this order:
#'
#' - `name`: the column.
#' - `type`: the type `crosstable()` gives it, or `NA` for a column added to
#'   the summary later, such as `.data_label`.
#' - `survey_only`: `TRUE` for `.count_respondents`, which only a summary of
#'   survey data has (#685), and which is not one of the columns a summary is
#'   sorted by.
#'
#' A column that is not listed here is taken for an independent variable by
#' [get_indep_col_names()] when the summary does not say which they are.
#'
#' @return A data frame with one row per column.
#'
#' @keywords internal
summary_columns <- function() {
  cols <- matrix(
    ncol = 3,
    byrow = TRUE,
    c(
      ".variable_name",            "character", "FALSE",
      ".variable_position",        "integer",   "FALSE",
      ".variable_label",           "character", "FALSE",
      ".variable_label_original",  NA,          "FALSE",
      ".variable_label_prefix",    NA,          "FALSE",
      ".category",                 "factor",    "FALSE",
      ".count",                    "integer",   "FALSE",
      ".count_se",                 "double",    "FALSE",
      ".count_respondents",        "integer",   "TRUE",
      ".count_per_dep",            "integer",   "FALSE",
      ".count_per_dep_se",         "double",    "FALSE",
      ".count_per_indep_group",    "integer",   "FALSE",
      ".count_per_indep_group_se", "double",    "FALSE",
      ".proportion",               "double",    "FALSE",
      ".proportion_se",            "double",    "FALSE",
      ".mean",                     "double",    "FALSE",
      ".mean_se",                  "double",    "FALSE",
      ".median",                   "double",    "FALSE",
      ".data_label",               NA,          "FALSE",
      ".comb_categories",          NA,          "FALSE",
      ".sum_value",                NA,          "FALSE",
      ".id",                       NA,          "FALSE",
      ".tooltip",                  NA,          "FALSE",
      ".onclick",                  NA,          "FALSE",
      ".percentage",               NA,          "FALSE",
      # Order columns from the centralized sorting system
      ".dep_order",                NA,          "FALSE",
      ".indep_order",              NA,          "FALSE",
      ".category_order",           NA,          "FALSE"
    )
  )
  data.frame(
    name = cols[, 1],
    type = cols[, 2],
    survey_only = as.logical(cols[, 3])
  )
}

#' A Summary from Its Columns
#'
#' Gives `x` the columns of a summary from `crosstable()`, in their order and
#' followed by `indep`. A column of [summary_columns()] that `x` lacks is
#' added, filled with `NA` of its type, except `.count_respondents`, which is
#' kept only where `x` has it. Other columns are dropped. The independent
#' variables are recorded in the attribute `saros_indep`.
#'
#' @param x A data frame.
#' @param indep Character vector of the independent variables in `x`.
#'
#' @return A data frame.
#'
#' @keywords internal
new_saros_summary <- function(x, indep = character()) {
  cols <- summary_columns()
  made <- cols[
    !is.na(cols$type) & (!cols$survey_only | cols$name %in% names(x)),
    ,
    drop = FALSE
  ]
  for (i in which(!made$name %in% names(x))) {
    x[[made$name[i]]] <- rep(
      switch(
        made$type[i],
        character = NA_character_,
        integer = NA_integer_,
        double = NA_real_,
        factor = factor(NA)
      ),
      nrow(x)
    )
  }
  x <- x[, c(made$name, indep), drop = FALSE]
  attr(x, "saros_indep") <- as.character(indep)
  x
}
