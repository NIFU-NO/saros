# Two survey cycles in one figure or table: `makeme(cycle_var = )` (#659).

#' The Output Types That Can Show Two Survey Cycles
#'
#' @return A character vector.
#'
#' @keywords internal
cycle_types <- function() {
  c("cat_plot_html", "cat_table_html", "cat_plot_docx", "cat_table_docx")
}

#' Whether a Call Compares Two Survey Cycles
#'
#' @param args List of makeme function arguments.
#'
#' @return `TRUE` or `FALSE`.
#'
#' @keywords internal
cycles_on <- function(args) {
  !is.null(args$cycle_var)
}

#' The Cycle as a Factor, the Current Cycle First
#'
#' @param x The column of the cycles.
#' @param current,previous The current and the previous cycle, as text.
#'
#' @return A factor with the levels `current` and `previous`, and the label
#'   of `x`.
#'
#' @keywords internal
cycle_factor <- function(x, current, previous) {
  out <- factor(as.character(x), levels = c(current, previous))
  attr(out, "label") <- attr(x, "label")
  out
}

#' Prepare the Data of Two Survey Cycles
#'
#' Internal helper of [makeme()] (#659). Keeps the rows of the current and
#' the previous cycle, and makes the cycle the independent variable: a factor
#' with the current cycle first, so that it is drawn on top and comes first
#' in a table.
#'
#' @param args List of makeme function arguments, from `check_options()`.
#' @param data The data frame, or the variables of a survey design.
#' @param survey The survey design, or `NULL`.
#' @param dep_pos,indep_pos The positions of `dep` and `indep` in `data`.
#' @param call The call to name in an error.
#'
#' @return A list of `args`, `data`, `survey` and `indep_pos`.
#'
#' @keywords internal
prepare_cycles <- function(
  args,
  data,
  survey,
  dep_pos,
  indep_pos,
  call = rlang::caller_env()
) {
  cycle_var <- args$cycle_var
  if (!rlang::is_string(cycle_var) || !cycle_var %in% colnames(data)) {
    cli::cli_abort(
      "{.arg cycle_var} must name a column of {.arg data}.",
      call = call
    )
  }
  if (length(indep_pos) > 0) {
    cli::cli_abort(
      c(
        "{.arg cycle_var} cannot be combined with {.arg indep}.",
        i = "The cycle takes the place of {.arg indep}: a bar, or a panel, for each cycle."
      ),
      call = call
    )
  }
  if (cycle_var %in% names(dep_pos)) {
    cli::cli_abort(
      "{.arg cycle_var} {.val {cycle_var}} cannot also be in {.arg dep}.",
      call = call
    )
  }
  for (arg in c("cycle_current", "cycle_previous")) {
    x <- args[[arg]]
    if (!(is.atomic(x) && length(x) == 1 && !is.na(x))) {
      cli::cli_abort(
        "{.arg {arg}} must be a single value of {.arg cycle_var}.",
        call = call
      )
    }
  }
  current <- as.character(args$cycle_current)
  previous <- as.character(args$cycle_previous)
  if (identical(current, previous)) {
    cli::cli_abort(
      "{.arg cycle_current} and {.arg cycle_previous} must differ.",
      call = call
    )
  }
  cycle <- as.character(data[[cycle_var]])
  absent <- setdiff(c(current, previous), cycle)
  if (length(absent) > 0) {
    cli::cli_abort(
      "{.arg cycle_var} {.val {cycle_var}} has no rows with {.val {absent}}.",
      call = call
    )
  }
  comparable <- args$cycle_comparable
  if (!is.null(comparable)) {
    if (!is.character(comparable)) {
      cli::cli_abort(
        "{.arg cycle_comparable} must be {.code NULL} or the names of questions.",
        call = call
      )
    }
    not_columns <- setdiff(comparable, colnames(data))
    if (length(not_columns) > 0) {
      cli::cli_abort(
        "{.arg cycle_comparable} names {cli::qty(not_columns)} {?a column/columns} not in {.arg data}: {.val {not_columns}}.",
        call = call
      )
    }
  }

  # The rows of the two cycles
  keep <- cycle %in% c(current, previous)
  if (!is.null(survey)) {
    survey <- srvyr::filter(survey, !!keep)
    survey$variables[[cycle_var]] <- cycle_factor(
      survey$variables[[cycle_var]],
      current,
      previous
    )
    data <- survey_variables(survey)
  } else {
    data <- dplyr::filter(data, !!keep)
    data[[cycle_var]] <- cycle_factor(data[[cycle_var]], current, previous)
  }

  args$cycle_current <- current
  args$cycle_previous <- previous
  args$cycle_comparable <- if (is.null(comparable)) {
    names(dep_pos)
  } else {
    intersect(comparable, names(dep_pos))
  }
  # The cycles keep their order, the current first, and neither is hidden
  # as a whole: the hide rules work on each question instead
  args$sort_indep_by <- ".factor_order"
  args$descend_indep <- FALSE
  args$hide_indep_cat_for_all_crowds_if_hidden_for_crowd <- FALSE
  if (identical(args$cycle_display[1], "panel")) {
    args$inverse <- TRUE
  }

  list(
    args = args,
    data = data,
    survey = survey,
    indep_pos = stats::setNames(match(cycle_var, colnames(data)), cycle_var)
  )
}

#' Check the Output Type of Two Survey Cycles
#'
#' @param args List of makeme function arguments, as validated.
#' @param call The call to name in an error.
#'
#' @return `args`, invisibly, when the type can show two cycles.
#'
#' @keywords internal
check_cycles <- function(args, call = rlang::caller_env()) {
  if (!cycles_on(args)) {
    given <- c("cycle_current", "cycle_previous", "cycle_comparable")
    given <- given[!vapply(args[given], is.null, logical(1))]
    if (length(given) > 0) {
      cli::cli_abort(
        "{.arg {given}} need{?s/} {.arg cycle_var}, the column of the cycles.",
        call = call
      )
    }
    return(invisible(args))
  }
  types <- cycle_types()
  if (!args$type %in% types) {
    cli::cli_abort(
      c(
        "{.arg cycle_var} works only for the output types {.or {.val {types}}}.",
        x = "{.arg type} is {.val {args$type}}."
      ),
      call = call
    )
  }
  invisible(args)
}

#' The Arguments for the Hide Rules of One Cycle
#'
#' @param args List of makeme function arguments.
#' @param which `"current"` or `"previous"`.
#'
#' @return `args`, with the rows of that cycle as `data` and no `indep`, so
#'   that the hide rules count the answers of that cycle alone.
#'
#' @keywords internal
cycle_args <- function(args, which = c("current", "previous")) {
  which <- rlang::arg_match(which)
  value <- if (which == "current") args$cycle_current else args$cycle_previous
  keep <- as.character(args$data[[args$cycle_var]]) == value
  args$data <- dplyr::filter(args$data, !!keep)
  args$indep <- character()
  args
}

#' The Questions Whose Previous Cycle Is Not Shown
#'
#' The previous cycle of a question is shown for a crowd only when the
#' question is comparable and passes the hide rules in the previous cycle,
#' for the crowd and for the crowds it follows. The current cycle has been
#' checked already: a question hidden in it is not shown at all.
#'
#' @param crowds The crowds filtered.
#' @param args List of makeme function arguments.
#'
#' @return A list named by crowd of the questions whose previous cycle is
#'   left out.
#'
#' @keywords internal
cycle_dropped <- function(crowds, args) {
  previous <- initialize_crowd_filtering(crowds, cycle_args(args, "previous"))
  omitted <- previous$omitted_cols_list
  not_comparable <- setdiff(args$dep, args$cycle_comparable)
  lapply(rlang::set_names(names(omitted)), function(crwd) {
    unique(c(
      not_comparable,
      unlist(omitted[c(crwd, linked_crowds(crwd, args, names(omitted)))])
    ))
  })
}

#' The Column of the Cycles in a Summary
#'
#' @param summary A data summary.
#' @param cycle_var The `cycle_var` of [makeme()].
#'
#' @return The cycle of each row, as text, without the "(N = ...)" of
#'   `add_n_to_indep_label`.
#'
#' @keywords internal
cycle_column <- function(summary, cycle_var) {
  original <- paste0(cycle_var, "_original")
  as.character(summary[[if (original %in% names(summary)) original else cycle_var]])
}

#' Leave Out the Previous Cycle of Some Questions
#'
#' @param summary A data summary.
#' @param dropped The questions whose previous cycle is left out, from
#'   [cycle_dropped()].
#' @param args List of makeme function arguments.
#'
#' @return `summary`, without those rows.
#'
#' @keywords internal
drop_previous_cycle <- function(summary, dropped, args) {
  if (is.null(summary) || nrow(summary) == 0 || length(dropped) == 0) {
    return(summary)
  }
  drop <- as.character(summary$.variable_name) %in% dropped &
    cycle_column(summary, args$cycle_var) == args$cycle_previous
  dplyr::filter(summary, !(!!drop))
}

#' The Current Cycle in the Top Panel
#'
#' The panels of a figure follow the levels of the cycle after
#' `process_indep_factor_levels()` has reversed them, which puts the
#' previous cycle on top. Reversed here first, the current cycle is on top,
#' as with bars.
#'
#' @param summary A data summary.
#' @param args List of makeme function arguments.
#'
#' @return `summary`, with the levels of the cycle reversed for the panels
#'   of a figure.
#'
#' @keywords internal
panel_cycle_order <- function(summary, args) {
  if (
    is.null(summary) ||
      !identical(args$cycle_display, "panel") ||
      !args$type %in% c("cat_plot_html", "cat_plot_docx") ||
      !is.factor(summary[[args$cycle_var]])
  ) {
    return(summary)
  }
  label <- attr(summary[[args$cycle_var]], "label")
  summary[[args$cycle_var]] <- forcats::fct_rev(summary[[args$cycle_var]])
  attr(summary[[args$cycle_var]], "label") <- label
  summary
}

#' The Rows of the Current Cycle
#'
#' @param summary A data summary.
#' @param args List of makeme function arguments.
#'
#' @return `summary`, with the rows of the current cycle only.
#'
#' @keywords internal
current_cycle_rows <- function(summary, args) {
  if (is.null(summary) || nrow(summary) == 0) {
    return(summary)
  }
  keep <- cycle_column(summary, args$cycle_var) == args$cycle_current
  dplyr::filter(summary, !!keep)
}

#' The Change From the Previous Cycle
#'
#' @param summary The data summary of a crowd, with both cycles.
#' @param args List of makeme function arguments.
#' @param pp Whether the change is in percentage points of the categories
#'   of `sort_dep_by`, instead of the change in the mean.
#'
#' @return A data frame of `.side_key`, for the current cycle of each
#'   question, and `.change`, `NA` where the previous cycle is not shown.
#'
#' @keywords internal
side_change <- function(summary, args, pp = FALSE) {
  if (is.null(summary) || nrow(summary) == 0) {
    return(data.frame(.side_key = character(), .change = numeric()))
  }
  variable <- as.character(summary$.variable_name)
  cycle <- cycle_column(summary, args$cycle_var)
  cell <- paste(variable, cycle, sep = "\r")
  value <- if (pp) {
    categories <- dep_rank_categories(list(summary), args$sort_dep_by)
    shares <- ifelse(
      as.character(summary$.category) %in% categories,
      summary$.proportion,
      0
    )
    tapply(shares, cell, sum, na.rm = TRUE) * 100
  } else {
    means <- summary$.mean[!duplicated(cell)]
    stats::setNames(means, cell[!duplicated(cell)])
  }
  questions <- unique(variable)
  current <- paste(questions, args$cycle_current, sep = "\r")
  previous <- paste(questions, args$cycle_previous, sep = "\r")
  data.frame(
    .side_key = current,
    .change = unname(value[current] - value[previous]),
    stringsAsFactors = FALSE
  )
}
