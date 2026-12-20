# Survey data in makeme() (#685)
#
# A survey design (`tbl_svy` from srvyr, `survey.design` from survey) holds
# its variables in a data frame of its own, `$variables`. makeme() selects,
# checks and counts the variables for the hide rules in that data frame, as
# for any other data, and takes the summaries from the design, so that they
# are weighted. Until #685 makeme() selected the variables in the design
# itself and stopped, whatever the type.

# The output types whose summaries have a method for survey designs
survey_types <- c(
  "cat_plot_html",
  "cat_table_html",
  "cat_plot_docx",
  "cat_table_docx",
  # Scored for each respondent, and weighted by the design's weights (#660)
  "theme_table_html",
  "theme_plot_html"
)

is_survey_data <- function(x) {
  inherits(x, "survey.design")
}

# The design as a `tbl_svy`, the class crosstable() has a method for
as_saros_survey <- function(data, call = rlang::caller_env()) {
  rlang::check_installed(
    "srvyr",
    reason = "to use survey data in `makeme()`.",
    call = call
  )
  if (!inherits(data, "tbl_svy")) {
    data <- srvyr::as_survey(data)
  }
  data
}

# The variables of a survey design, or the data frame itself
survey_variables <- function(data) {
  if (is_survey_data(data)) {
    return(data$variables)
  }
  data
}

check_survey_type <- function(type, call = rlang::caller_env()) {
  if (type %in% survey_types) {
    return(invisible())
  }
  cli::cli_abort(
    c(
      "{.arg type} = {.val {type}} does not support survey data.",
      "i" = "For survey data, use one of {.or {.val {survey_types}}}.",
      "i" = "For results without weights, give {.arg data} as the variables of the design, {.code data$variables}."
    ),
    call = call
  )
}
