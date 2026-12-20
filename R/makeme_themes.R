# One score for each theme: `makeme(type = "theme_table_html")` and
# `"theme_plot_html"`, with `themes`, `theme_score`, `theme_positive` and
# `theme_min_answered` (#660).

#' The Output Types of Theme Scores
#'
#' @return A character vector.
#'
#' @keywords internal
theme_types <- function() {
  c("theme_table_html", "theme_plot_html")
}

#' Whether an Output Type Gives Theme Scores
#'
#' @param type The `type` of [makeme()].
#'
#' @return `TRUE` or `FALSE`.
#'
#' @keywords internal
is_theme_type <- function(type) {
  rlang::is_string(type) && type %in% theme_types()
}

# A data frame with the character or factor columns `cols`, without NA
is_data_frame_of <- function(x, cols) {
  is.data.frame(x) &&
    nrow(x) > 0 &&
    all(cols %in% names(x)) &&
    all(vapply(
      cols,
      function(col) {
        (is.character(x[[col]]) || is.factor(x[[col]])) && !anyNA(x[[col]])
      },
      logical(1)
    ))
}

#' Check `themes` and `theme_positive`
#'
#' The rules of `validate_makeme_options()` for the two arguments.
#'
#' @param x The value of the argument.
#'
#' @return `TRUE` when `x` is `NULL` or of the expected kind.
#'
#' @keywords internal
is_themes <- function(x) {
  is.null(x) || is_data_frame_of(x, c("theme", "variable"))
}

#' @rdname is_themes
#' @keywords internal
is_theme_positive <- function(x) {
  is.null(x) ||
    (is.character(x) && length(x) > 0 && !anyNA(x)) ||
    is_data_frame_of(x, c("theme", "category"))
}

#' Check the Arguments of the Theme Scores
#'
#' Internal helper of [setup_and_validate_makeme_args()]. For a theme type,
#' checks `themes` and `theme_positive` against the data, and makes `dep`
#' the questions of the themes, in their order.
#'
#' @param args List of makeme function arguments.
#' @param data The data frame.
#' @param call The call to name in an error.
#'
#' @return `args`, with `dep` the questions of the themes, and `themes` a
#'   data frame of character columns `theme` and `variable` for these.
#'
#' @keywords internal
check_themes <- function(args, data, call = rlang::caller_env()) {
  if (!is_theme_type(args$type)) {
    return(args)
  }
  themes <- args$themes
  if (is.null(themes)) {
    cli::cli_abort(
      c(
        "{.arg themes} is needed for {.arg type} = {.val {args$type}}.",
        i = "A data frame with a row for each question of a theme, in the columns {.code theme} and {.code variable}."
      ),
      call = call
    )
  }
  themes <- data.frame(
    theme = as.character(themes$theme),
    variable = as.character(themes$variable),
    stringsAsFactors = FALSE
  )
  unknown <- setdiff(themes$variable, colnames(data))
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.arg themes} names {cli::qty(unknown)} {?a variable/variables} that {?is/are} not in {.arg data}: {.var {unknown}}.",
        i = "The column {.code variable} holds the column names of the questions."
      ),
      call = call
    )
  }
  if (length(args$indep) > 0) {
    cli::cli_abort(
      "{.arg type} = {.val {args$type}} does not take {.arg indep}.",
      call = call
    )
  }

  # The questions of the themes that `dep` selects, in the order of `themes`
  themes <- themes[themes$variable %in% args$dep, , drop = FALSE]
  if (nrow(themes) == 0) {
    cli::cli_abort(
      "None of the questions of {.arg themes} are among {.arg dep}.",
      call = call
    )
  }
  dep <- unique(themes$variable)

  is_mean <- identical(args$theme_score, "mean")
  scored_as <- vapply(
    dep,
    function(v) {
      x <- data[[v]]
      if (is.factor(x)) {
        "factor"
      } else if (is.numeric(x)) {
        "numeric"
      } else if (is.character(x) || is.logical(x)) {
        "character"
      } else {
        class(x)[1]
      }
    },
    character(1)
  )
  allowed <- if (is_mean) c("factor", "numeric") else c("factor", "character")
  wrong <- dep[!scored_as %in% allowed]
  if (length(wrong) > 0) {
    cli::cli_abort(
      c(
        "{.arg theme_score} = {.val {args$theme_score}} needs {if (is_mean) 'factors or numbers' else 'categories'}.",
        x = "Not so: {.var {wrong}}.",
        i = if (is_mean) {
          "A theme of text answers can be scored by {.code theme_score = \"share\"}."
        } else {
          "A theme of numbers can be scored by {.code theme_score = \"mean\"}."
        }
      ),
      call = call
    )
  }

  if (!is_mean) {
    positive <- args$theme_positive
    if (is.null(positive)) {
      cli::cli_abort(
        "{.arg theme_positive} is needed for {.code theme_score = \"share\"}: the categories that count as positive.",
        call = call
      )
    }
    for (theme in unique(themes$theme)) {
      categories <- theme_positive_for(positive, theme)
      if (length(categories) == 0) {
        cli::cli_abort(
          "{.arg theme_positive} has no categories for the theme {.val {theme}}.",
          call = call
        )
      }
      present <- unique(unlist(lapply(
        themes$variable[themes$theme == theme],
        function(v) {
          x <- data[[v]]
          if (is.factor(x)) levels(x) else unique(as.character(x))
        }
      )))
      if (!any(categories %in% present)) {
        cli::cli_abort(
          c(
            "None of the positive categories of the theme {.val {theme}} are categories of its questions.",
            x = "{.arg theme_positive}: {.val {categories}}.",
            i = "The questions have {.val {present}}."
          ),
          call = call
        )
      }
    }
  }

  args$themes <- themes
  args$dep <- dep
  args
}

#' The Positive Categories of a Theme
#'
#' @param positive The `theme_positive` of [makeme()].
#' @param theme The name of a theme.
#'
#' @return A character vector.
#'
#' @keywords internal
theme_positive_for <- function(positive, theme) {
  if (is.data.frame(positive)) {
    unique(as.character(positive$category[
      as.character(positive$theme) == theme
    ]))
  } else {
    as.character(positive)
  }
}

#' Work Out the Theme Scores of Every Crowd
#'
#' Internal helper of [makeme()] for the theme types (#660). Scores the
#' themes for every crowd that was filtered, hides a theme scored for too few
#' respondents, and hides it too for the crowds that follow that crowd: the
#' others and the parent follow the target, and every crowd follows those of
#' `hide_for_all_crowds_if_hidden_for_crowd`.
#'
#' @inheritParams process_all_crowds
#'
#' @return `args`, with `theme_summaries`, a list named by crowd of the data
#'   frames from [summarize_theme_data()] without the hidden themes.
#'
#' @keywords internal
prepare_theme_summaries <- function(
  args,
  omitted_cols_list,
  kept_indep_cats_list,
  data,
  survey = NULL
) {
  crowds <- names(omitted_cols_list)
  summaries <- lapply(rlang::set_names(crowds), function(crwd) {
    crowd <- crowd_subset(
      crwd,
      args,
      omitted_cols_list,
      kept_indep_cats_list,
      data,
      args$mesos_var,
      args$mesos_group,
      survey = survey,
      quiet = TRUE
    )
    if (is.null(crowd)) {
      return(NULL)
    }
    summarize_theme_data(
      data = crowd$data,
      themes = args$themes[args$themes$variable %in% crowd$dep, , drop = FALSE],
      score = args$theme_score,
      positive = args$theme_positive,
      min_answered = args$theme_min_answered,
      categories_treated_as_na = args$categories_treated_as_na,
      weights = if (!is.null(crowd$survey)) stats::weights(crowd$survey)
    )
  })

  # A theme is shown for a crowd when it is scored for enough respondents
  min_n <- unnamed_threshold(args$hide_for_crowd_if_valid_n_below)
  all_themes <- unique(args$themes$theme)
  hidden <- lapply(summaries, function(x) {
    shown <- if (!is.null(x)) x$.theme[x$.n > 0 & x$.n >= min_n]
    setdiff(all_themes, shown)
  })

  for (crwd in names(summaries)) {
    linked <- intersect(args$hide_for_all_crowds_if_hidden_for_crowd, crowds)
    if (crwd %in% c("others", "parent") && "target" %in% crowds) {
      linked <- c(linked, "target")
    }
    hide <- unique(c(hidden[[crwd]], unlist(hidden[linked])))
    if (!is.null(summaries[[crwd]])) {
      x <- summaries[[crwd]]
      summaries[crwd] <- list(x[!x$.theme %in% hide, , drop = FALSE])
    }
  }
  args$theme_summaries <- summaries
  args
}

#' Score the Themes
#'
#' @param data A data frame, the rows of one crowd.
#' @param themes A data frame of the columns `theme` and `variable`: the
#'   questions of each theme that are left for the crowd.
#' @param score `"mean"` or `"share"`.
#' @param positive For `"share"`, the `theme_positive` of [makeme()].
#' @param min_answered The share of a theme's questions a respondent must
#'   have answered to be scored.
#' @param categories_treated_as_na Categories that are not valid answers.
#' @param weights `NULL`, or a weight for each row of `data`.
#'
#' @return A data frame with a row for each theme with questions left, in
#'   their order: `.theme`, `.score` (a mean, or a share from 0 to 1, `NA`
#'   when no respondent is scored), `.n` (the respondents scored) and
#'   `.n_questions` (the questions it is scored from).
#'
#' @keywords internal
summarize_theme_data <- function(
  data,
  themes,
  score = "mean",
  positive = NULL,
  min_answered = 0.5,
  categories_treated_as_na = NULL,
  weights = NULL
) {
  rows <- lapply(unique(as.character(themes$theme)), function(theme) {
    questions <- unique(as.character(themes$variable[themes$theme == theme]))
    questions <- intersect(questions, colnames(data))
    if (length(questions) == 0) {
      return(NULL)
    }
    categories <- if (identical(score, "share")) {
      theme_positive_for(positive, theme)
    }
    values <- matrix(
      unlist(
        lapply(questions, function(v) {
          theme_answer_values(
            data[[v]],
            score = score,
            positive = categories,
            categories_treated_as_na = categories_treated_as_na
          )
        }),
        use.names = FALSE
      ),
      nrow = nrow(data)
    )
    answered <- rowSums(!is.na(values))
    # Scored when the respondent has answered enough of the questions; the
    # small tolerance keeps a share such as 0.5 of 2 questions exact
    scored <- answered > 0 & answered >= min_answered * length(questions) - 1e-9
    person <- rowMeans(values[scored, , drop = FALSE], na.rm = TRUE)
    w <- if (is.null(weights)) rep(1, sum(scored)) else weights[scored]
    data.frame(
      .theme = theme,
      .score = if (sum(scored) > 0) sum(w * person) / sum(w) else NA_real_,
      .n = sum(scored),
      .n_questions = length(questions),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(
      .theme = character(),
      .score = numeric(),
      .n = integer(),
      .n_questions = integer(),
      stringsAsFactors = FALSE
    )
  }
  out
}

#' The Value of Each Answer to a Question of a Theme
#'
#' @param x The answers to one question.
#' @param score `"mean"` or `"share"`.
#' @param positive For `"share"`, the positive categories.
#' @param categories_treated_as_na Categories that are not valid answers.
#'
#' @return A numeric vector, `NA` for an answer that is not valid: for
#'   `"mean"`, the level code among the valid levels of a factor, or the
#'   number; for `"share"`, 1 for a positive category and 0 for another.
#'
#' @keywords internal
theme_answer_values <- function(
  x,
  score = "mean",
  positive = NULL,
  categories_treated_as_na = NULL
) {
  if (is.numeric(x) && !is.factor(x)) {
    return(as.numeric(x))
  }
  answer <- as.character(x)
  valid <- !is.na(answer) & !answer %in% categories_treated_as_na
  out <- if (identical(score, "share")) {
    as.numeric(answer %in% positive)
  } else {
    as.numeric(match(answer, setdiff(levels(x), categories_treated_as_na)))
  }
  out[!valid] <- NA_real_
  out
}

#' The Threshold for the Variables Not Named
#'
#' @param thresholds A threshold of a hide rule: a number, or numbers named
#'   by variable with at most one unnamed value (#662).
#'
#' @return The unnamed value, or 0 when every value is named.
#'
#' @keywords internal
unnamed_threshold <- function(thresholds) {
  nms <- names(thresholds)
  if (is.null(nms)) {
    return(unname(thresholds[[1]]))
  }
  unnamed <- thresholds[is.na(nms) | nms == ""]
  if (length(unnamed) > 0) unname(unnamed[[1]]) else 0
}
