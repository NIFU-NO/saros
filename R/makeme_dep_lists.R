# The first and last questions, and the sort by the difference from a
# reference crowd: `makeme(dep_first_n = , dep_last_n = , sort_dep_reference =
# , sort_dep_difference = )` (#661).

#' Whether the Questions Are Chosen or Sorted Here
#'
#' @param args List of makeme function arguments.
#'
#' @return `TRUE` when `dep_first_n`, `dep_last_n` or `sort_dep_reference` is
#'   set.
#'
#' @keywords internal
dep_lists_on <- function(args) {
  !is.null(args$dep_first_n) ||
    !is.null(args$dep_last_n) ||
    !is.null(args$sort_dep_reference)
}

#' The Output Types Whose Questions Can Be Chosen
#'
#' The categorical types: those whose summary [summarize_cat_cat_data()] makes
#' and whose questions `sort_dep_by` sorts.
#'
#' @return A character vector.
#'
#' @keywords internal
dep_lists_types <- function() {
  c("cat_plot_html", "cat_table_html", "cat_plot_docx", "cat_table_docx")
}

#' The Keys of `sort_dep_by` That Measure a Share
#'
#' @return A character vector.
#'
#' @keywords internal
dep_share_keys <- function() {
  setdiff(.saros.env$summary_data_sort1, ".range")
}

#' Check the Arguments That Choose the Questions
#'
#' Internal helper of [setup_and_validate_makeme_args()], after the rules of
#' `validate_makeme_options()` have passed. A `sort_dep_by` that is not
#' character is left to the sorting code, which names it (#651).
#'
#' @param args List of makeme function arguments.
#' @param call The call to name in an error.
#'
#' @return `args`, invisibly, when the arguments can be used.
#'
#' @keywords internal
check_dep_lists <- function(args, call = rlang::caller_env()) {
  if (!dep_lists_on(args)) {
    return(invisible(args))
  }
  set <- c(
    if (!is.null(args$dep_first_n)) "dep_first_n",
    if (!is.null(args$dep_last_n)) "dep_last_n",
    if (!is.null(args$sort_dep_reference)) "sort_dep_reference"
  )
  types <- dep_lists_types()
  if (!args$type %in% types) {
    cli::cli_abort(
      c(
        "{.arg {set}} work{?s/} only for the output types {.or {.val {types}}}.",
        x = "{.arg type} is {.val {args$type}}."
      ),
      call = call
    )
  }
  reference <- args$sort_dep_reference
  if (!is.null(reference) && length(setdiff(args$crowd, reference)) == 0) {
    cli::cli_abort(
      c(
        "{.arg crowd} must contain a crowd other than the reference, {.val {reference}}.",
        i = "{.arg sort_dep_reference} is the crowd the others are compared with."
      ),
      call = call
    )
  }
  sort_by <- args$sort_dep_by
  if (!is.character(sort_by)) {
    return(invisible(args))
  }
  # Categories, which the summary checks against the data, start without a dot
  categories <- !any(startsWith(sort_by, "."))
  compared <- c(dep_share_keys(), ".mean", ".median")
  if (!is.null(reference)) {
    if (!categories && !(length(sort_by) == 1 && sort_by %in% compared)) {
      cli::cli_abort(
        c(
          "{.arg sort_dep_by} must measure something two crowds can be compared on when {.arg sort_dep_reference} is set.",
          x = "{.arg sort_dep_by} is {.val {sort_by}}.",
          i = "Use a share ({.or {.val {dep_share_keys()}}}, or one or more categories), {.val .mean} or {.val .median}."
        ),
        call = call
      )
    }
  } else {
    ordered_by <- c(
      ".variable_position",
      ".variable_label",
      ".variable_name",
      ".range",
      ".count",
      ".proportion",
      compared
    )
    if (!categories && !(length(sort_by) == 1 && sort_by %in% ordered_by)) {
      cli::cli_abort(
        c(
          "{.arg sort_dep_by} cannot choose the questions of {.arg {set}}.",
          x = "{.arg sort_dep_by} is {.val {sort_by}}.",
          i = "Use {.or {.val {ordered_by}}}, or one or more categories."
        ),
        call = call
      )
    }
  }
  invisible(args)
}

#' The Crowd That Chooses the Questions
#'
#' The first crowd in `crowd` that is not the reference, taken before
#' [reorder_crowd_array()] changes the order of `crowd`.
#'
#' @param args List of makeme function arguments.
#'
#' @return A string, or `NULL` when the questions are not chosen.
#'
#' @keywords internal
dep_lists_crowd <- function(args) {
  if (!dep_lists_on(args)) {
    return(NULL)
  }
  setdiff(args$crowd, args$sort_dep_reference)[1]
}

#' Choose the Questions to Show
#'
#' Internal helper of [makeme()] for `dep_first_n`, `dep_last_n` and
#' `sort_dep_reference` (#661). Ranks the questions that no crowd hides by
#' the summary of the crowd that chooses them, or by its difference from the
#' reference, and keeps the first and the last.
#'
#' @inheritParams process_all_crowds
#'
#' @return `args`, with `dep` the questions chosen, in the order they were
#'   ranked in, and `dep_rank` the same, for [apply_dep_rank()].
#'
#' @keywords internal
choose_dep <- function(
  args,
  omitted_cols_list,
  kept_indep_cats_list,
  data,
  ...,
  survey = NULL
) {
  # A question hidden for any crowd, the reference and a target worked out
  # for the others included, is not among those to choose from
  candidates <- setdiff(args$dep, unlist(omitted_cols_list))
  args$dep <- candidates

  values <- NULL
  if (length(candidates) > 0) {
    full_category_levels <- compute_full_category_levels(
      data = data,
      dep = candidates,
      showNA = args$showNA,
      categories_treated_as_na = args$categories_treated_as_na
    )
    summary_of <- function(crwd) {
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
      # The warnings come again from the output, for the questions it shows
      summary <- suppressWarnings(crowd_data_summary(
        crowd,
        args,
        full_category_levels = full_category_levels,
        ...
      ))
      # With two survey cycles, the questions are ranked by the current
      # one (#659)
      if (cycles_on(args)) {
        summary <- current_cycle_rows(summary, args)
      }
      summary
    }
    reference <- args$sort_dep_reference
    chooser <- summary_of(args$dep_lists_crowd)
    reference_summary <- if (!is.null(reference)) summary_of(reference)
    # A share is taken over the same categories in both crowds
    categories <- dep_rank_categories(
      list(chooser, reference_summary),
      args$sort_dep_by
    )
    values <- dep_rank_values(
      chooser,
      sort_by = args$sort_dep_by,
      dep = candidates,
      indep = args$indep,
      categories = categories
    )
    if (!is.null(reference)) {
      reference_values <- dep_rank_values(
        reference_summary,
        sort_by = args$sort_dep_by,
        dep = candidates,
        indep = args$indep,
        categories = categories
      )
      values <- values - reference_values[names(values)]
      if (identical(args$sort_dep_difference, "absolute")) {
        values <- abs(values)
      }
    }
    values <- values[!is.na(values)]
  }

  ranked <- dep_rank(values, dep = candidates, descend = args$descend)
  chosen <- cut_dep_lists(ranked, args$dep_first_n, args$dep_last_n)
  args$dep <- chosen
  args$dep_rank <- chosen
  args
}

#' The Categories of a Share
#'
#' @param summaries A list of data summaries from [summarize_cat_cat_data()],
#'   or `NULL`s.
#' @param sort_by The `sort_dep_by` of [makeme()].
#'
#' @return The categories whose share `sort_by` measures, taken from the
#'   categories present in any of the summaries, or `NULL` when `sort_by` is
#'   not a share.
#'
#' @keywords internal
dep_rank_categories <- function(summaries, sort_by) {
  summaries <- Filter(Negate(is.null), summaries)
  if (length(summaries) == 0) {
    return(NULL)
  }
  if (length(sort_by) == 1 && sort_by %in% dep_share_keys()) {
    category <- unlist(
      lapply(summaries, function(x) as.character(x$.category)),
      use.names = FALSE
    )
    all_levels <- levels(summaries[[1]]$.category)
    return(subset_vector(all_levels[all_levels %in% category], sort_by))
  }
  if (!any(startsWith(sort_by, "."))) {
    return(sort_by)
  }
  NULL
}

#' The Value Each Question Is Ranked By
#'
#' @param summary A data summary from [summarize_cat_cat_data()], or `NULL`.
#' @param sort_by The `sort_dep_by` of [makeme()], as checked by
#'   [check_dep_lists()].
#' @param dep The questions, in the order of the call.
#' @param indep The independent variables.
#' @param categories For a share, the categories from [dep_rank_categories()].
#'
#' @return A numeric vector named by question, for the questions in
#'   `summary`. A share is the sum of the proportions of `categories`; it,
#'   `.mean` and `.median` are averaged over the groups of `indep`. Otherwise
#'   as in [add_dep_order()].
#'
#' @keywords internal
dep_rank_values <- function(
  summary,
  sort_by,
  dep,
  indep = NULL,
  categories = NULL
) {
  if (is.null(summary) || nrow(summary) == 0) {
    return(stats::setNames(numeric(), character()))
  }
  summary$.variable_name <- as.character(summary$.variable_name)
  groups <- c(".variable_name", intersect(indep, names(summary)))
  per_question <- function(x) {
    stats::setNames(x$.value, x$.variable_name)
  }
  # Averaged over the groups of indep
  over_groups <- function(x) {
    x |>
      dplyr::summarise(
        .value = mean(.data$.value, na.rm = TRUE),
        .by = tidyselect::all_of(".variable_name")
      ) |>
      per_question()
  }

  if (!is.null(categories)) {
    summary |>
      dplyr::summarise(
        .value = sum(
          .data$.proportion[.data$.category %in% categories],
          na.rm = TRUE
        ),
        .by = tidyselect::all_of(groups)
      ) |>
      over_groups()
  } else if (sort_by %in% c(".mean", ".median")) {
    summary |>
      dplyr::distinct(dplyr::across(tidyselect::all_of(c(groups, sort_by)))) |>
      dplyr::rename(.value = tidyselect::all_of(sort_by)) |>
      over_groups()
  } else if (sort_by == ".variable_position") {
    questions <- unique(summary$.variable_name)
    stats::setNames(as.numeric(match(questions, dep)), questions)
  } else if (sort_by %in% c(".variable_name", ".variable_label")) {
    questions <- unique(data.frame(
      name = summary$.variable_name,
      key = as.character(summary[[sort_by]])
    ))
    stats::setNames(
      as.numeric(rank_labels_alphabetically(questions$key)),
      questions$name
    )
  } else if (sort_by == ".range") {
    summary |>
      dplyr::summarise(
        .mean_prop = mean(.data$.proportion, na.rm = TRUE),
        .by = c(".variable_name", ".category")
      ) |>
      dplyr::summarise(
        .value = {
          vals <- .data$.mean_prop[!is.na(.data$.mean_prop)]
          if (length(vals) < 2) 0 else max(vals) - min(vals)
        },
        .by = ".variable_name"
      ) |>
      per_question()
  } else {
    # .count and .proportion, aggregated as add_dep_order() does
    summary |>
      dplyr::summarise(
        .value = if (sort_by == ".count") {
          sum(.data[[sort_by]], na.rm = TRUE)
        } else {
          max(.data[[sort_by]], na.rm = TRUE)
        },
        .by = ".variable_name"
      ) |>
      per_question()
  }
}

#' Rank the Questions
#'
#' @param values A numeric vector named by question, from [dep_rank_values()].
#' @param dep The questions, in the order of the call.
#' @param descend Whether the largest value comes first.
#'
#' @return The names of `values`, ranked. Questions with the same value keep
#'   their order in `dep`.
#'
#' @keywords internal
dep_rank <- function(values, dep, descend = TRUE) {
  if (length(values) == 0) {
    return(character())
  }
  sign <- if (isTRUE(descend)) -1 else 1
  names(values)[order(sign * values, match(names(values), dep))]
}

#' Keep the First and the Last Questions
#'
#' @param ranked The questions, ranked, from [dep_rank()].
#' @param first_n,last_n The `dep_first_n` and `dep_last_n` of [makeme()].
#'
#' @return The first `first_n` and the last `last_n` of `ranked`, in their
#'   order; all of `ranked` when both are `NULL`. The first take at most the
#'   first half of `ranked`, rounded up, and the last at most the rest, so
#'   that two calls, one for each, never show the same question.
#'
#' @keywords internal
cut_dep_lists <- function(ranked, first_n = NULL, last_n = NULL) {
  if (is.null(first_n) && is.null(last_n)) {
    return(ranked)
  }
  v <- length(ranked)
  first <- if (!is.null(first_n)) {
    ranked[seq_len(min(first_n, ceiling(v / 2)))]
  }
  last <- if (!is.null(last_n)) {
    k <- min(last_n, floor(v / 2))
    ranked[v - k + seq_len(k)]
  }
  c(first, last)
}

#' Put the Questions of a Summary in the Order They Were Chosen In
#'
#' Sets the order a sort by `sort_dep_by` would have set: `.dep_order`, the
#' levels of `.variable_label` and the order of the rows. Every crowd gets
#' the order of the crowd that chose the questions, and ordered factors are
#' sorted too.
#'
#' @param summary A data summary from [summarize_cat_cat_data()].
#' @param dep_rank The questions, in the order they were chosen in.
#' @param args List of makeme function arguments, for
#'   `labels_always_at_top` and `labels_always_at_bottom`.
#'
#' @return `summary`, reordered.
#'
#' @keywords internal
apply_dep_rank <- function(summary, dep_rank, args) {
  rank <- match(as.character(summary$.variable_name), dep_rank)
  summary$.dep_order <- rank
  labels <- as.character(summary$.variable_label)
  summary$.variable_label <- factor(
    labels,
    levels = unique(labels[order(rank)])
  )
  summary <- summary[order(rank), , drop = FALSE]
  summary |>
    shift_labels_always_at(
      labels_always_at = args$labels_always_at_bottom,
      after = Inf
    ) |>
    shift_labels_always_at(
      labels_always_at = args$labels_always_at_top,
      after = 0
    )
}
