#' Add an Index: the Average of Related Questions
#'
#' @description
#' `add_index()` adds a column with the average of a set of questions for
#' each respondent, such as the items of an instrument. The column is numeric
#' and can be used as `dep` in [makeme()], for instance with
#' `type = "int_plot_html"`. `index_note()` gives a sentence for the caption
#' that says what the index is the average of, and what its ends mean.
#'
#' @details
#' A respondent is scored as in the section *Theme scores* of [makeme()]:
#'
#' * An answer to a factor counts as 1, 2, 3 and so on, in the order of the
#'   levels, and a number as itself.
#' * `NA` and the categories of `categories_treated_as_na`, such as "Don't
#'   know", are not answers, and the levels are counted without them.
#' * The index is the average of the questions the respondent has answered. It
#'   is `NA` for a respondent who has answered fewer than `min_answered` of
#'   them.
#'
#' The questions must have the same scale. A question worded in the opposite
#' direction of the others must be in `reverse`, or it pulls the average
#' towards the middle. Whether the questions measure the same thing is for you
#' to judge.
#'
#' @param data *Your data.frame/tibble or srvyr-object*
#'
#'   `obj:<data.frame>|obj:<tbl_df>|obj:<srvyr>` // Required
#'
#' @param dep *The questions of the index*
#'
#'   `<tidyselect>` // Required
#'
#'   Factors with the same levels, or numbers.
#'
#' @param reverse *Questions to turn around*
#'
#'   `<tidyselect>` // *default:* `NULL` (`optional`)
#'
#'   Questions among `dep` that are worded in the opposite direction. The
#'   lowest category then counts as the highest, and so on. Only for factors,
#'   as the ends of the scale of a number are not known.
#'
#' @param name *Name of the new column*
#'
#'   `scalar<character>` // *default:* `".index"` (`optional`)
#'
#' @param label *Label of the new column*
#'
#'   `scalar<character>` // *default:* `NULL` (`optional`)
#'
#'   The name of the index for the reader. With `NULL`, the part before
#'   `label_separator` that the labels of the questions share.
#'
#' @param min_answered *Share of the questions to answer*
#'
#'   `scalar<double>` // *default:* `0.5` (`optional`)
#'
#' @param categories_treated_as_na *Categories that are not answers*
#'
#'   `vector<character>` // *default:* `NULL` (`optional`)
#'
#'   With `NULL`, the setting of [makeme()], from [global_settings_set()].
#'
#' @param label_separator *Label separator*
#'
#'   `scalar<character>` // *default:* `" - "` (`optional`)
#'
#' @return `add_index()` returns `data` with the new column.
#'
#'   `index_note()` returns a string, such as "Average of 4 questions, from 1
#'   (Strongly disagree) to 4 (Strongly agree).". The text is the
#'   `translations` entry `index_note` of [makeme()], or `index_note_numbers`
#'   for questions that are numbers, as set with [global_settings_set()] or
#'   [global_settings_set_language()].
#'
#' @export
#' @examples
#' survey <- add_index(ex_survey, dep = p_1:p_4, label = "Support of the parties")
#' index_note(survey)
#' makeme(
#'   data = survey, dep = .index, indep = x1_sex,
#'   type = "int_plot_html", interval_label = "mean"
#' )
#'
#' # A question worded in the opposite direction
#' survey <- add_index(ex_survey, dep = p_1:p_4, reverse = p_2)
add_index <- function(
  data,
  dep,
  reverse = NULL,
  name = ".index",
  label = NULL,
  min_answered = 0.5,
  categories_treated_as_na = NULL,
  label_separator = " - "
) {
  check_arg(
    data,
    validate_rule(
      function(x) is.data.frame(x) || is_survey_data(x),
      "a data frame or a survey design"
    )
  )
  check_arg(name, validate_string_rule())
  check_arg(label, validate_string_rule(null_allowed = TRUE))
  check_arg(min_answered, validate_double_rule(min = 0, max = 1))
  check_arg(
    categories_treated_as_na,
    validate_character_vector_rule(null_allowed = TRUE)
  )
  check_arg(label_separator, validate_string_rule())
  variables <- survey_variables(data)

  dep <- names(variables)[
    tidyselect::eval_select(rlang::enquo(dep), data = variables)
  ]
  reverse <- names(variables)[
    tidyselect::eval_select(rlang::enquo(reverse), data = variables)
  ]
  if (length(dep) == 0) {
    cli::cli_abort("{.arg dep} selects no questions.")
  }
  not_in_dep <- setdiff(reverse, dep)
  if (length(not_in_dep) > 0) {
    cli::cli_abort(
      "{.arg reverse} must be among {.arg dep}. Not so: {.var {not_in_dep}}."
    )
  }
  if (is.null(categories_treated_as_na)) {
    categories_treated_as_na <-
      global_settings_get(fn_name = "makeme")$categories_treated_as_na
  }

  is_factor <- vapply(variables[dep], is.factor, logical(1))
  is_number <- !is_factor & vapply(variables[dep], is.numeric, logical(1))
  wrong <- dep[!is_factor & !is_number]
  if (length(wrong) > 0) {
    cli::cli_abort(c(
      "An index needs factors or numbers.",
      "x" = "Not so: {.var {wrong}}."
    ))
  }
  scales <- unique(lapply(variables[dep], function(x) {
    if (is.factor(x)) setdiff(levels(x), categories_treated_as_na)
  }))
  if (length(scales) > 1) {
    cli::cli_abort(c(
      "The questions of an index must have the same scale.",
      "x" = "{.var {dep}} have {length(scales)} different ones.",
      "i" = "Give them the same levels, in the same order."
    ))
  }
  scale <- scales[[1]]
  if (length(reverse) > 0 && is.null(scale)) {
    cli::cli_abort(c(
      "{.arg reverse} is only for factors, as the ends of the scale of a number are not known.",
      "i" = "Turn {.var {reverse}} around in the data first."
    ))
  }

  values <- vapply(
    dep,
    function(v) {
      x <- theme_answer_values(
        variables[[v]],
        categories_treated_as_na = categories_treated_as_na
      )
      if (v %in% reverse) length(scale) + 1 - x else x
    },
    numeric(nrow(variables))
  )
  values <- matrix(values, nrow = nrow(variables))
  index <- score_respondents(values, min_answered)

  if (is.null(label)) {
    label <- get_main_question(
      as.character(get_raw_labels(variables, col_pos = dep)),
      label_separator = label_separator,
      warn_multiple = FALSE
    )
  }
  attr(index, "label") <- label
  attr(index, "saros_index") <- list(n = length(dep), scale = scale)
  if (is_survey_data(data)) {
    data$variables[[name]] <- index
  } else {
    data[[name]] <- index
  }
  data
}

#' @rdname add_index
#' @export
index_note <- function(data, name = ".index") {
  check_arg(name, validate_string_rule())
  index <- attr(survey_variables(data)[[name]], "saros_index", exact = TRUE)
  if (is.null(index)) {
    cli::cli_abort(c(
      "{.arg data} has no index {.var {name}}.",
      "i" = "Make it with {.fn add_index}."
    ))
  }
  translations <- makeme_translations()
  if (is.null(index$scale)) {
    return(sprintf(translations$index_note_numbers, index$n))
  }
  k <- length(index$scale)
  sprintf(
    translations$index_note,
    index$n,
    1L,
    index$scale[1],
    k,
    index$scale[k]
  )
}

# The average of each row of `values`, the answers of a respondent to the
# questions of an index or a theme: `NA` when they have answered fewer than
# the share `min_answered` of them, or none
score_respondents <- function(values, min_answered) {
  answered <- rowSums(!is.na(values))
  # The small tolerance keeps a share such as 0.5 of 2 questions exact
  scored <- answered > 0 & answered >= min_answered * ncol(values) - 1e-9
  out <- rep(NA_real_, nrow(values))
  out[scored] <- rowMeans(values[scored, , drop = FALSE], na.rm = TRUE)
  out
}
