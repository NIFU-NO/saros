# Columns of numbers beside the bars of cat_plot_html:
# `makeme(side_columns = )` (#657).

#' The Keywords of `side_columns`
#'
#' @return A character vector.
#'
#' @keywords internal
side_column_keys <- function() {
  c(
    "mean",
    "share_na",
    "mean_all",
    "mean_target",
    "mean_others",
    "mean_parent",
    # The change from the previous survey cycle (#659)
    "change",
    "change_pp"
  )
}

#' The Crowds Compared in the Side Columns
#'
#' @param side_columns The `side_columns` of [makeme()].
#'
#' @return The crowds of the `mean_<crowd>` keywords, in their order.
#'
#' @keywords internal
side_column_crowds <- function(side_columns) {
  if (!is.character(side_columns)) {
    return(character())
  }
  sub("^mean_", "", side_columns[startsWith(side_columns, "mean_")])
}

#' Check the Side Columns
#'
#' @param args List of makeme function arguments, as validated.
#' @param call The call to name in an error.
#'
#' @return `args`, invisibly, when the side columns can be drawn.
#'
#' @keywords internal
check_side_columns <- function(args, call = rlang::caller_env()) {
  if (is.null(args$side_columns)) {
    return(invisible(args))
  }
  if (!identical(args$type, "cat_plot_html")) {
    cli::cli_abort(
      c(
        "{.arg side_columns} works only for {.code type = \"cat_plot_html\"}.",
        x = "{.arg type} is {.val {args$type}}."
      ),
      call = call
    )
  }
  if (isTRUE(args$vertical)) {
    cli::cli_abort(
      "{.arg side_columns} needs horizontal bars, {.code vertical = FALSE}.",
      call = call
    )
  }
  change <- intersect(c("change", "change_pp"), args$side_columns)
  if (length(change) > 0 && !cycles_on(args)) {
    cli::cli_abort(
      c(
        "{.arg side_columns} {.val {change}} need{?s/} {.arg cycle_var}.",
        i = "It is the change from the previous survey cycle."
      ),
      call = call
    )
  }
  if ("change_pp" %in% args$side_columns && !sorts_by_categories(args$sort_dep_by)) {
    cli::cli_abort(
      c(
        "{.code side_columns = \"change_pp\"} needs {.arg sort_dep_by} to name categories.",
        i = "Such as {.val .upper}, or the categories themselves: the change is in their share."
      ),
      call = call
    )
  }
  if ("share_na" %in% args$side_columns && length(args$categories_treated_as_na) == 0) {
    cli::cli_abort(
      c(
        "{.code side_columns = \"share_na\"} needs {.arg categories_treated_as_na}.",
        i = "It is the share of the answers in those categories, such as \"Don't know\"."
      ),
      call = call
    )
  }
  invisible(args)
}

#' Whether `sort_dep_by` Names Categories
#'
#' @param sort_by The `sort_dep_by` of [makeme()].
#'
#' @return `TRUE` for a share, such as `".upper"`, or category names.
#'
#' @keywords internal
sorts_by_categories <- function(sort_by) {
  is.character(sort_by) &&
    length(sort_by) > 0 &&
    ((length(sort_by) == 1 && sort_by %in% dep_share_keys()) ||
      !any(startsWith(sort_by, ".")))
}

#' The Key That Joins the Side Columns to the Bars
#'
#' @param data A data frame with `.variable_name` and the columns of `indep`.
#' @param indep The independent variables.
#'
#' @return A character vector, one element for each row: the question and
#'   its groups of `indep`. A group is named without the "(N = ...)" of
#'   `add_n_to_indep_label`, which differs between crowds.
#'
#' @keywords internal
side_key <- function(data, indep = character()) {
  parts <- c(
    list(as.character(data[[".variable_name"]])),
    lapply(indep, function(x) {
      original <- paste0(x, "_original")
      as.character(data[[if (original %in% names(data)) original else x]])
    })
  )
  do.call(paste, c(parts, sep = "\r"))
}

#' The Means of a Summary, by Question and Group
#'
#' @param summary A data summary from [summarize_cat_cat_data()], or `NULL`.
#' @param indep The independent variables.
#'
#' @return A data frame of `.side_key` and `.mean`, one row for each question
#'   and group.
#'
#' @keywords internal
side_means <- function(summary, indep = character()) {
  if (is.null(summary) || nrow(summary) == 0) {
    return(data.frame(.side_key = character(), .mean = numeric()))
  }
  indep <- intersect(indep, names(summary))
  out <- data.frame(
    .side_key = side_key(summary, indep),
    .mean = summary[[".mean"]],
    stringsAsFactors = FALSE
  )
  out[!duplicated(out$.side_key), , drop = FALSE]
}

#' Work Out the Means of the Crowds of the Side Columns
#'
#' Internal helper of [makeme()] for the `mean_<crowd>` keywords of
#' `side_columns` (#657). Summarises each crowd with its own hide rules, so
#' that a question hidden for it has no mean.
#'
#' @inheritParams process_all_crowds
#'
#' @return `args`, with `side_comparisons`, a list named by crowd of data
#'   frames from [side_means()].
#'
#' @keywords internal
prepare_side_columns <- function(
  args,
  omitted_cols_list,
  kept_indep_cats_list,
  data,
  ...,
  survey = NULL
) {
  full_category_levels <- compute_full_category_levels(
    data = data,
    dep = args$dep,
    showNA = args$showNA,
    categories_treated_as_na = args$categories_treated_as_na
  )
  crowds <- side_column_crowds(args$side_columns)
  args$side_comparisons <- lapply(rlang::set_names(crowds), function(crwd) {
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
      return(side_means(NULL))
    }
    # The warnings come from the output of the crowds asked for
    summary <- suppressWarnings(crowd_data_summary(
      crowd,
      args,
      full_category_levels = full_category_levels,
      ...
    ))
    side_means(summary, args$indep)
  })
  args
}

#' The Values of the Side Columns of a Crowd
#'
#' @param crowd A list from [crowd_subset()].
#' @param summary The crowd's data summary.
#' @param args List of makeme function arguments, with `side_comparisons`
#'   from [prepare_side_columns()] when a crowd is compared.
#'
#' @return A data frame of `.side_key` and a column `.side_<keyword>` for
#'   each keyword of `side_columns`, `NA` where there is no value.
#'
#' @keywords internal
side_column_values <- function(crowd, summary, args) {
  indep <- intersect(args$indep, names(summary))
  out <- data.frame(
    .side_key = unique(side_key(summary, indep)),
    stringsAsFactors = FALSE
  )
  for (key in args$side_columns) {
    values <- if (key == "mean") {
      side_means(summary, indep)
    } else if (key == "share_na") {
      side_share_na(crowd, unique(as.character(summary$.variable_name)), indep, args)
    } else if (key %in% c("change", "change_pp")) {
      side_change(summary, args, pp = key == "change_pp")
    } else {
      args$side_comparisons[[sub("^mean_", "", key)]]
    }
    out[[paste0(".side_", key)]] <- values[[2]][match(out$.side_key, values$.side_key)]
  }
  out
}

#' The Share of the Answers in `categories_treated_as_na`
#'
#' @param crowd A list from [crowd_subset()].
#' @param questions The questions shown.
#' @param indep The independent variables.
#' @param args List of makeme function arguments.
#'
#' @return A data frame of `.side_key` and `.share`: for each question and
#'   group, the share of those who answered (not `NA`) who chose one of the
#'   categories, weighted for survey data.
#'
#' @keywords internal
side_share_na <- function(crowd, questions, indep, args) {
  data <- crowd$data
  weights <- if (!is.null(crowd$survey)) {
    stats::weights(crowd$survey)
  } else {
    rep(1, nrow(data))
  }
  rows <- lapply(questions, function(v) {
    answer <- as.character(data[[v]])
    answered <- !is.na(answer)
    chosen <- answer %in% args$categories_treated_as_na
    group <- if (length(indep) > 0) {
      side_key(
        cbind(.variable_name = v, data[, indep, drop = FALSE]),
        indep
      )
    } else {
      rep(v, nrow(data))
    }
    keys <- unique(group[answered])
    data.frame(
      .side_key = keys,
      .share = vapply(
        keys,
        function(k) {
          in_group <- answered & group == k
          sum(weights[in_group & chosen]) / sum(weights[in_group])
        },
        numeric(1)
      ),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(.side_key = character(), .share = numeric())
  }
  out
}

#' The Headings of the Side Columns
#'
#' @param side_columns The `side_columns` of [makeme()].
#' @param translations The `translations` of [makeme()].
#'
#' @return A character vector, one heading for each column.
#'
#' @keywords internal
side_column_headings <- function(side_columns, translations) {
  vapply(
    side_columns,
    function(key) {
      if (key == "mean") {
        translations$side_heading_mean
      } else if (key == "share_na") {
        translations$side_heading_share_na
      } else if (key == "change") {
        translations$side_heading_change
      } else if (key == "change_pp") {
        translations$side_heading_change_pp
      } else {
        crowd <- sub("^mean_", "", key)
        name <- translations[[paste0("crowd_", crowd)]]
        sprintf(
          translations$side_heading_mean_crowd,
          if (rlang::is_string(name)) name else crowd
        )
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
}

#' The Text of a Side Column
#'
#' @param values The values of one column.
#' @param key Its keyword.
#' @param decimal_symbol The decimal symbol.
#'
#' @return A character vector: a mean with 1 decimal, a share in percent
#'   and a change in percentage points without decimals, a change with its
#'   sign, and `""` for `NA`.
#'
#' @keywords internal
side_column_text <- function(values, key, decimal_symbol = ".") {
  digits <- if (key %in% c("share_na", "change_pp")) 0 else 1
  shown <- round(if (key == "share_na") values * 100 else values, digits)
  # No sign on a change rounded to 0, nor "-0"
  shown[!is.na(shown) & shown == 0] <- 0
  out <- formatC(
    shown,
    format = "f",
    digits = digits,
    decimal.mark = decimal_symbol
  )
  if (key %in% c("change", "change_pp")) {
    positive <- !is.na(shown) & shown > 0
    out[positive] <- paste0("+", out[positive])
  }
  out[is.na(values)] <- ""
  out
}

#' Where the Side Columns Go in a Figure
#'
#' The columns are drawn to the right of the bars, on the axis of the
#' values, with their headings on a second axis at the top.
#'
#' @param side_columns The `side_columns` of [makeme()].
#' @param translations The `translations` of [makeme()].
#' @param prop_family Whether the bars show proportions, from 0 to 1.
#' @param max_value The largest value of a bar, when they do not.
#'
#' @return A list of `positions` and `headings` of the columns, the `upper`
#'   limit of the axis, and its `breaks` and `minor_breaks`, which stay
#'   under the bars.
#'
#' @keywords internal
side_layout <- function(side_columns, translations, prop_family, max_value) {
  if (prop_family || !is.finite(max_value) || max_value <= 0) {
    max_value <- 1
  }
  breaks <- if (prop_family) {
    seq(0, 1, by = .25)
  } else {
    b <- pretty(c(0, max_value))
    b[b <= max_value * (1 + 1e-9)]
  }
  start <- if (prop_family) 1.015 + .02 else max_value * 1.1
  step <- .18 * max_value
  k <- length(side_columns)
  headings <- side_column_headings(side_columns, translations)
  list(
    positions = start + step * (seq_len(k) - .5),
    headings = string_wrap(headings, width = 10),
    upper = start + step * k,
    breaks = breaks,
    minor_breaks = if (length(breaks) > 1) {
      (breaks[-1] + breaks[-length(breaks)]) / 2
    }
  )
}

#' The Text of the Side Columns, One Row for Each Bar and Column
#'
#' @param data The data of the figure, with the `.side_*` columns.
#' @param side_columns The `side_columns` of [makeme()].
#' @param positions Where the columns go, from [side_layout()].
#' @param by The columns of the axis and of the facets.
#' @param decimal_symbol The decimal symbol.
#'
#' @return A data frame of the columns `by`, `.side_y` and `.side_label`.
#'
#' @keywords internal
side_text_data <- function(data, side_columns, positions, by, decimal_symbol = ".") {
  cols <- paste0(".side_", side_columns)
  data <- data[, unique(c(by, cols)), drop = FALSE]
  data <- data[!duplicated(data[, by, drop = FALSE]), , drop = FALSE]
  rows <- lapply(seq_along(side_columns), function(i) {
    out <- data[, by, drop = FALSE]
    out$.side_y <- rep(positions[i], nrow(out))
    out$.side_label <- side_column_text(
      data[[cols[i]]],
      side_columns[i],
      decimal_symbol = decimal_symbol
    )
    out
  })
  do.call(rbind, rows)
}
