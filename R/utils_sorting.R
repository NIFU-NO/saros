#' Validate a `sort_indep_by` key against what `add_indep_order()` implements
#'
#' `add_indep_order()` previously fell back to an unsorted `seq_len(nrow(data))`
#' for anything it did not recognize, so a typo silently produced unsorted
#' output with no indication that the argument had been ignored (#600).
#'
#' @param sort_by The `sort_indep_by` value supplied by the user.
#' @param data Dataset, used to read the available `.category` levels.
#' @param call Calling environment for the error message.
#' @return `invisible(TRUE)`, or aborts.
#'
#' @keywords internal
validate_sort_indep_by <- function(sort_by, data, call = rlang::caller_env()) {
  if (is.null(sort_by) || length(sort_by) == 0) return(invisible(TRUE))

  keys <- .saros.env$allowed_indep_sort_keys
  if (length(sort_by) == 1 && sort_by %in% keys) return(invisible(TRUE))

  categories <- if (".category" %in% names(data)) {
    levels(data$.category)
  } else {
    character(0)
  }
  if (all(sort_by %in% categories)) return(invisible(TRUE))

  unsupported <- setdiff(sort_by, c(keys, categories))
  if (length(unsupported) == 0) unsupported <- sort_by
  cli::cli_abort(
    c(
      x = "Invalid {.arg sort_indep_by}: {.val {unsupported}}.",
      i = "Supported key{?s}: {.val {keys}}.",
      i = if (length(categories) > 0) {
        "Or one or more categories present in the data: {.val {categories}}."
      } else {
        "No categories are available in the data to sort by."
      }
    ),
    call = call
  )
}

#' Validate that a column-based sort references an existing column
#'
#' Fails fast with an informative error when `sort_by` names a column
#' (from the allowed whitelist) that is not present in `data`.
#' Only performs validation for scalar `sort_by`; non-scalar values
#' (e.g. category vectors) are skipped since they are validated by
#' [validate_sort_category()] instead.
#'
#' @param sort_by Character scalar, or `NULL`. The column name to sort by.
#'   Non-scalar values are silently accepted (no column validation).
#' @param data Data frame to check.
#' @param allowed Character vector of whitelisted column names.
#' @param call Calling environment for error reporting.
#'
#' @return `TRUE` invisibly if valid.
#' @keywords internal
validate_sort_column <- function(
  sort_by,
  data,
  allowed = .saros.env$allowed_dep_sort_columns,
  call = rlang::caller_env()
) {
  if (is.null(sort_by) || length(sort_by) != 1) return(invisible(TRUE))
  if (!(sort_by %in% allowed)) return(invisible(TRUE))
  if (sort_by %in% names(data)) return(invisible(TRUE))

  available <- intersect(allowed, names(data))
  available_msg <- if (length(available) > 0) {
    cli::format_inline("Available columns: {.var {available}}.")
  } else {
    cli::format_inline("None of the sortable columns ({.var {allowed}}) are present in the data.")
  }

  cli::cli_abort(
    c(
      x = "Column {.var {sort_by}} not found in data.",
      i = available_msg,
      i = "Column {.var {sort_by}} may not have been computed for this output type."
    ),
    call = call
  )
}

#' Validate that category-based sort references categories present in data
#'
#' Fails fast with an informative error when `sort_by` names one or more
#' categories that do not exist in the `.category` column of `data`.
#'
#' @param sort_by Character vector of category names to sort by.
#' @param data Data frame containing a `.category` column.
#' @param call Calling environment for error reporting.
#'
#' @return `TRUE` invisibly if valid.
#' @keywords internal
validate_sort_category <- function(
  sort_by,
  data,
  call = rlang::caller_env()
) {
  if (is.null(sort_by) || length(sort_by) == 0) return(invisible(TRUE))
  # Only validate when sort_by looks like user-supplied categories
  # (not dot-prefixed internal column/method names)
  if (all(startsWith(sort_by, "."))) return(invisible(TRUE))

  if (!".category" %in% names(data)) return(invisible(TRUE))

  categories_in_data <- unique(as.character(data$.category))
  missing <- setdiff(sort_by, categories_in_data)

  if (length(missing) == 0) return(invisible(TRUE))

  cli::cli_abort(
    c(
      x = "Sort {cli::qty(missing)} categor{?y/ies} not found in data: {.val {missing}}.",
      i = "Available categories: {.val {categories_in_data}}."
    ),
    call = call
  )
}

#' Create sorting order variables for output dataframe
#'
#' This module provides centralized sorting functionality to ensure consistent
#' ordering across all output types (tables, plots) by using explicit order
#' columns instead of relying on factor levels that can be overridden.

#' Apply comprehensive sorting order to survey data
#'
# Updated to reference .saros.env for allowed columns
#' @param data Dataset with survey results
#' @param sort_dep_by How to sort dependent variables
#' @param sort_indep_by How to sort independent variable categories
#' @param sort_category_by How to sort response categories
#' @param descend Whether to reverse the dependent variable order
#' @return Dataset with added order columns: .dep_order, .indep_order, .category_order
#'
#' @keywords internal
add_sorting_order_vars <- function(
  data,
  sort_dep_by = ".variable_position",
  sort_indep_by = ".factor_order",
  sort_category_by = NULL,
  descend = FALSE,
  descend_indep = FALSE
) {
  data |>
    add_dep_order(sort_dep_by, descend) |>
    add_indep_order(sort_indep_by, descend_indep) |>
    add_category_order(sort_category_by) |>
    apply_final_arrangement()
}


descend_if_descending <- function(x, descend) {
  if (isTRUE(descend)) {
    max_x <- suppressWarnings(max(x, na.rm = TRUE))
    if (is.finite(max_x)) {
      return(max_x - x + 1)
    }
  }
  x
}

#' Rank category labels alphabetically
#'
#' The ordering value behind `sort_indep_by = ".variable_label"`. `rank()` on
#' a factor ranks by level code, which made the key indistinguishable from
#' `".factor_order"` (#617). The labels are compared as text instead, in the
#' C-locale collation `add_dep_order()` gets from `dplyr::arrange()`, so the
#' key means the same thing on both sides. An `"NA"` category -- which is how
#' the summaries carry missing values when `showNA` keeps them -- stays last,
#' as it does under every other key, rather than being filed under N.
#'
#' @param x Factor or character vector of category labels
#' @return Integer vector with one rank per element, tied within a category;
#'   `NA` where `x` is `NA`
#'
#' @keywords internal
rank_labels_alphabetically <- function(x) {
  labels <- as.character(x)
  present <- unique(labels[!is.na(labels)])
  ordered <- c(
    sort(present[present != "NA"], method = "radix"),
    present[present == "NA"]
  )
  match(labels, ordered)
}


#' Apply sorting with optional descending order
#'
#' Unified helper to consistently handle ascending/descending sort order
#' across all sorting functions.
#'
#' @param data Dataset to arrange
#' @param order_col Symbol/name of the column to sort by
#' @param descend Whether to sort in descending order
#' @return Arranged dataset
#' @keywords internal
arrange_with_order <- function(data, order_col, descend = FALSE) {
  if (descend) {
    data |> dplyr::arrange(dplyr::desc({{ order_col }}))
  } else {
    data |> dplyr::arrange({{ order_col }})
  }
}


#' Add dependent variable ordering
#'
#' @param data Dataset
#' @param sort_by Sorting method for dependent variables
#' @param descend Whether to reverse the order
#' @return Dataset with .dep_order column added
#'
#' @keywords internal
add_dep_order <- function(data, sort_by, descend = FALSE) {
  # Convert NULL to default
  if (is.null(sort_by)) {
    sort_by <- ".variable_position"
  }

  # Validate early: column exists or categories exist

  validate_sort_column(sort_by, data, allowed = .saros.env$allowed_dep_sort_columns)
  validate_sort_category(sort_by, data)

  # Calculate base order based on sort method

  if (all(sort_by %in% ".variable_position")) {
    # Order by .variable_position (numeric) if available; otherwise by factor level of .variable_label
    if (".variable_position" %in% names(data)) {
      dep_map <- data |>
        dplyr::distinct(.data$.variable_name, .data$.variable_position) |>
        arrange_with_order(.data$.variable_position, descend = descend) |>
        dplyr::mutate(order_rank = dplyr::row_number()) |>
        dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))
      data <- dplyr::left_join(
        data,
        dep_map,
        by = ".variable_name",
        relationship = "many-to-one"
      )
      data$.dep_order <- data$order_rank
      data$order_rank <- NULL
    } else {
      dep_map <- data |>
        dplyr::distinct(.data$.variable_name) |>
        arrange_with_order(.data$.variable_name, descend = descend) |>
        dplyr::mutate(order_rank = dplyr::row_number()) |>
        dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))
      data <- dplyr::left_join(
        data,
        dep_map,
        by = ".variable_name",
        relationship = "many-to-one"
      )
      data$.dep_order <- data$order_rank
      data$order_rank <- NULL
    }
  } else if (all(sort_by %in% ".variable_label")) {
    # Alphabetical order by variable labels (character-based)
    dep_map <- data |>
      dplyr::distinct(.data$.variable_name, .data$.variable_label) |>
      dplyr::mutate(.label_chr = as.character(.data$.variable_label)) |>
      arrange_with_order(.data$.label_chr, descend = descend) |>
      dplyr::mutate(order_rank = dplyr::row_number()) |>
      dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))
    data <- dplyr::left_join(
      data,
      dep_map,
      by = ".variable_name",
      relationship = "many-to-one"
    )
    data$.dep_order <- data$order_rank
    data$order_rank <- NULL
  } else if (all(sort_by %in% ".variable_name")) {
    # Alphabetical order by variable names
    dep_map <- data |>
      dplyr::distinct(.data$.variable_name) |>
      arrange_with_order(.data$.variable_name, descend = descend) |>
      dplyr::mutate(order_rank = dplyr::row_number()) |>
      dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))
    data <- dplyr::left_join(
      data,
      dep_map,
      by = ".variable_name",
      relationship = "many-to-one"
    )
    data$.dep_order <- data$order_rank
    data$order_rank <- NULL
  } else if (all(sort_by %in% unique(data$.category))) {
    # Category-based sorting (e.g., "A bit", "Not at all", etc.)
    if (length(sort_by) == 1) {
      # Single category: sort by count values for that specific category
      data$.dep_order <- calculate_category_order(
        data,
        sort_by[1],
        descend = descend
      )
    } else {
      # Multiple categories: sort by sum of counts for those categories
      # This uses .sum_value which should be pre-calculated
      if (".sum_value" %in% names(data)) {
        data$.dep_order <- calculate_sum_value_order(data, descend = descend)
      } else {
        # Fallback: calculate the sum ourselves
        data$.dep_order <- calculate_multiple_category_order(
          data,
          sort_by,
          descend = descend
        )
      }
    }
  } else if (
    length(sort_by) == 1 &&
      sort_by[1] %in% .saros.env$allowed_dep_sort_columns &&
      sort_by[1] %in% names(data)
  ) {
    # Direct column sorting (whitelisted): .count, .proportion, .mean, .median, .sum_value
    data$.dep_order <- calculate_column_order(
      data,
      sort_by[1],
      descend = descend
    )
  } else if (length(sort_by) == 1 && sort_by == ".range") {
    # Sort by range of proportions (max - min) across categories per variable
    if (!".proportion" %in% names(data)) {
      cli::cli_abort(
        c(
          x = "{.val .range} sorting requires a {.var .proportion} column.",
          i = "This output type may not compute proportions. Use a different {.arg sort_dep_by} value."
        )
      )
    }
    # Aggregate mean proportion per (variable, category) first to handle
    # bivariate data with multiple indep groups, then compute range per variable
    range_map <- data |>
      dplyr::summarize(
        .mean_prop = mean(.data$.proportion, na.rm = TRUE),
        .by = c(".variable_name", ".category")
      ) |>
      dplyr::summarize(
        .range = {
          vals <- .data$.mean_prop[!is.na(.data$.mean_prop)]
          if (length(vals) < 2) 0 else max(vals) - min(vals)
        },
        .by = ".variable_name"
      ) |>
      arrange_with_order(.data$.range, descend = descend) |>
      dplyr::mutate(order_rank = dplyr::row_number()) |>
      dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))
    data <- dplyr::left_join(
      data, range_map, by = ".variable_name", relationship = "many-to-one"
    )
    data$.dep_order <- data$order_rank
    data$order_rank <- NULL
  } else if (
    length(sort_by) == 1 && all(sort_by %in% .saros.env$summary_data_sort1)
  ) {
    # Calculate order based on upper category proportions (.upper, .top, .bottom, .lower, .mid_upper, .mid_lower)
    data$.dep_order <- calculate_proportion_order(
      data,
      sort_by,
      descend = descend
    )
  } else {
    # Default fallback: by .variable_position if present, else by factor level order of .variable_label
    if (".variable_position" %in% names(data)) {
      dep_map <- data |>
        dplyr::distinct(.data$.variable_name, .data$.variable_position) |>
        arrange_with_order(.data$.variable_position, descend = descend) |>
        dplyr::mutate(order_rank = dplyr::row_number()) |>
        dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))
      data <- dplyr::left_join(
        data,
        dep_map,
        by = ".variable_name",
        relationship = "many-to-one"
      )
      data$.dep_order <- data$order_rank
      data$order_rank <- NULL
    } else {
      dep_map <- data |>
        dplyr::distinct(.data$.variable_name) |>
        arrange_with_order(.data$.variable_name, descend = descend) |>
        dplyr::mutate(order_rank = dplyr::row_number()) |>
        dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))
      data <- dplyr::left_join(
        data,
        dep_map,
        by = ".variable_name",
        relationship = "many-to-one"
      )
      data$.dep_order <- data$order_rank
      data$order_rank <- NULL
    }
  }

  data
}

#' Add independent variable category ordering
#'
#' @param data Dataset
#' @param sort_by Sorting method for independent categories (NULL = no sorting)
#' @param descend Whether to reverse the order
#' @return Dataset with .indep_order column added
#'
#' @keywords internal
add_indep_order <- function(
  data,
  sort_by = ".factor_order",
  descend = FALSE
) {
  # Get the independent variable column
  indep_col <- get_indep_col_name(data)
  if (is.null(indep_col)) {
    # No independent variable column found, return with default ordering
    data$.indep_order <- 1
    return(data)
  }

  # If the independent variable is an ordered factor, always respect its level
  # order regardless of sort_by (precedence rule). Only reverse when descend.
  indep_vals <- data[[indep_col]]
  if (is.ordered(indep_vals)) {
    ord <- as.integer(indep_vals)
    ord <- descend_if_descending(ord, isTRUE(descend))
    data$.indep_order <- ord
    return(data)
  }

  # Accept NULL and treat as factor order
  if (is.null(sort_by)) {
    sort_by <- ".factor_order"
  }

  # Validate early: reject keys the dispatch below cannot honor, then check
  # that the column or categories are actually present.
  validate_sort_indep_by(sort_by, data)
  validate_sort_column(sort_by, data, allowed = .saros.env$allowed_indep_sort_columns)
  validate_sort_category(sort_by, data)

  # Apply ascending order column sorting if it's not ".variable_label" (which should remain in existing order)
  data$.indep_order <- if (length(sort_by) == 1 && sort_by == ".factor_order") {
    # Respect the factor order of the independent variable
    if (!is.factor(indep_vals)) {
      # Preserve first-seen order if not already a factor
      indep_vals <- factor(indep_vals, levels = unique(indep_vals))
    }
    ord <- as.integer(indep_vals)
    ord <- descend_if_descending(ord, isTRUE(descend))
    ord
  } else if (length(sort_by) == 1 && sort_by == ".variable_label") {
    # `descend_if_descending()` rather than `order(-rank(x))`: `.indep_order`
    # is consumed as a per-row rank, but `order()` returns a permutation. The
    # two only coincide when every category contributes the same number of
    # rows, so the old expression scrambled the order whenever they did not --
    # a group missing a category, or NA in only some groups (#614).
    descend_if_descending(
      rank_labels_alphabetically(indep_vals),
      isTRUE(descend)
    )
  } else if (length(sort_by) == 1 && startsWith(sort_by, ".")) {
    # Handle special sorting methods (.top, .bottom, .upper, .lower, .count, etc.)
    if (
      sort_by %in%
        c(".top", ".bottom", ".upper", ".lower", ".mid_upper", ".mid_lower")
    ) {
      # Proportion-based sorting
      calculate_indep_proportion_order(data, sort_by, indep_col, descend)
    } else if (sort_by %in% c(".count", ".count_per_indep_group")) {
      # Count-based sorting. Matched exactly rather than by ".count" prefix, so
      # a near-miss key cannot be silently treated as ".count" (#600).
      calculate_indep_column_order(data, sort_by, indep_col, descend)
    } else if (sort_by %in% c(".mean", ".median", ".sum_value")) {
      # Statistical measures (whitelisted)
      calculate_indep_column_order(data, sort_by, indep_col, descend)
    } else {
      # Fallback to 1-based ordering if unrecognized
      seq_len(nrow(data))
    }
  } else {
    # Category-based sorting or multiple categories
    if (length(sort_by) == 1 && sort_by %in% levels(data$.category)) {
      # Single category
      calculate_indep_category_order(data, sort_by, indep_col, descend)
    } else if (all(sort_by %in% levels(data$.category))) {
      # Multiple categories - sum their values
      calculate_indep_sum_value_order(data, sort_by, indep_col, descend)
    } else {
      # Fallback if categories not found
      seq_len(nrow(data))
    }
  }

  data
}

#' Validate a `sort_indep_by` key against what an integer summary can honor
#'
#' `summarize_int_cat_data()` produces one row per dependent variable and
#' independent category, with no `.category` or `.proportion` column. The
#' proportion-based keys, `.sum_value` and category vectors therefore have no
#' meaning here. They used to be accepted and then silently discarded, along
#' with `descend_indep`; they now abort, in the spirit of #600 (#608).
#'
#' @param sort_by The `sort_indep_by` value supplied by the user.
#' @param call Calling environment for the error message.
#' @return `invisible(TRUE)`, or aborts.
#'
#' @keywords internal
validate_sort_indep_by_int <- function(sort_by, call = rlang::caller_env()) {
  if (is.null(sort_by) || length(sort_by) == 0) {
    return(invisible(TRUE))
  }

  keys <- .saros.env$allowed_indep_sort_keys_int
  if (length(sort_by) == 1 && sort_by %in% keys) {
    return(invisible(TRUE))
  }

  unsupported <- setdiff(sort_by, keys)
  # A vector is never usable here even when every element is a supported key,
  # so report what was actually passed rather than an empty difference.
  if (length(unsupported) == 0) {
    unsupported <- sort_by
  }
  cat_only <- intersect(unsupported, .saros.env$allowed_indep_sort_keys)
  cli::cli_abort(
    c(
      x = "Invalid {.arg sort_indep_by} for a numeric dependent variable: {.val {unsupported}}.",
      i = "Supported key{?s}: {.val {keys}}.",
      i = if (length(sort_by) > 1) {
        "Only a single key can be used; summing over several needs response categories, which a numeric dependent variable does not have."
      } else if (length(cat_only) > 0) {
        "{.val {cat_only}} orders by response categories, which a numeric dependent variable does not have."
      } else {
        "Category labels cannot be used, because a numeric dependent variable has no categories."
      }
    ),
    call = call
  )
}

#' Add independent variable ordering to an integer summary
#'
#' The counterpart to `add_indep_order()` for `summarize_int_cat_data()`
#' output, which has one row per dependent variable and independent category
#' rather than one per response category. Sets `.indep_order`, so that
#' `arrange_table_data()` and `get_indep_level_order()` pick the order up the
#' same way they do for a categorical dependent variable (#608).
#'
#' @param data An integer summary
#' @param indep Name of the independent variable, or `NULL`
#' @param sort_by How to sort the independent variable categories
#' @param descend Whether to reverse the resulting order
#' @param call Calling environment for error reporting
#' @return `data` with an `.indep_order` column
#'
#' @keywords internal
add_indep_order_int <- function(
  data,
  indep,
  sort_by = ".factor_order",
  descend = FALSE,
  call = rlang::caller_env()
) {
  if (is.null(sort_by) || length(sort_by) == 0) {
    sort_by <- ".factor_order"
  }
  # Validated even when there is nothing to sort, so that an unusable key is
  # reported rather than passing unnoticed whenever `indep` happens to be absent.
  validate_sort_indep_by_int(sort_by, call = call)

  if (!rlang::is_string(indep) || !indep %in% names(data)) {
    data$.indep_order <- 1
    return(data)
  }

  indep_values <- data[[indep]]

  # An ordered factor keeps its level order regardless of `sort_by`, the same
  # precedence rule `add_indep_order()` applies.
  if (is.ordered(indep_values)) {
    data$.indep_order <- descend_if_descending(
      as.integer(indep_values),
      isTRUE(descend)
    )
    return(data)
  }

  data$.indep_order <- if (sort_by == ".factor_order") {
    if (!is.factor(indep_values)) {
      indep_values <- factor(indep_values, levels = unique(indep_values))
    }
    descend_if_descending(as.integer(indep_values), isTRUE(descend))
  } else if (sort_by == ".variable_label") {
    # `descend_if_descending()` rather than `order(-rank(x))`: the latter mixes
    # rank and permutation semantics and gives a different answer depending on
    # how many rows share a category, which is not a reversal.
    descend_if_descending(
      rank_labels_alphabetically(indep_values),
      isTRUE(descend)
    )
  } else {
    # There is exactly one row per dependent variable and category, so the
    # summary column itself is the ordering value.
    column <- switch(
      sort_by,
      ".count" = "n_valid",
      ".count_per_indep_group" = "n_valid",
      ".mean" = "mean",
      ".median" = "median"
    )
    if (!column %in% names(data)) {
      cli::cli_abort(
        c(
          x = "Cannot sort by {.val {sort_by}}: column {.var {column}} is missing from the summary.",
          i = "This is a bug in saros; please report it."
        ),
        call = call
      )
    }
    calculate_indep_column_order(
      data,
      column_name = column,
      indep_col = indep,
      descend_indep = isTRUE(descend)
    )
  }

  data
}

#' Read the intended order of the independent variable's categories
#'
#' Content types that build their own tables rather than arranging
#' `data_summary` still need the category order the rest of the package
#' settled on. `.indep_order` is the authoritative source, because
#' `add_indep_order()` has already resolved `sort_indep_by` and
#' `descend_indep` into it. It is only present for categorical dependent
#' variables; `summarize_int_cat_data()` does no sorting, so a numeric
#' dependent variable falls back to the factor's own levels -- which is what
#' `arrange_table_data()` does in the same situation.
#'
#' @param data_summary Summarized data, possibly carrying `.indep_order`
#' @param data Raw dataset, used for the factor-level fallback
#' @param indep Name of the independent variable, or `NULL`
#' @return Character vector of category labels in order, or `NULL`
#'
#' @keywords internal
get_indep_level_order <- function(data_summary, data, indep) {
  if (!rlang::is_string(indep)) {
    return(NULL)
  }

  if (
    is.data.frame(data_summary) &&
      all(c(indep, ".indep_order") %in% names(data_summary))
  ) {
    # A summary stacking several independent variables repeats `.indep_order`
    # across its blocks, so narrow to the one being asked about (#613).
    if (".indep_name" %in% names(data_summary)) {
      data_summary <- data_summary[
        !is.na(data_summary[[".indep_name"]]) &
          data_summary[[".indep_name"]] == indep,
        ,
        drop = FALSE
      ]
    }
    ordered <- data_summary[
      order(data_summary[[".indep_order"]]),
      ,
      drop = FALSE
    ]
    levels_out <- unique(as.character(ordered[[indep]]))
    return(levels_out[!is.na(levels_out)])
  }

  if (!indep %in% names(data)) {
    return(NULL)
  }
  values <- data[[indep]]
  levels_out <- if (is.factor(values)) {
    levels(values)
  } else {
    unique(as.character(values))
  }
  levels_out[!is.na(levels_out)]
}

#' Identify the independent variable column(s) of a summary
#'
#' A summary from `crosstable()` records its independent variables in the
#' attribute `saros_indep` (#714), and these are returned while all of them
#' are columns of `data`. The tables rename them by their labels, and data
#' from elsewhere has no such record.
#'
#' Otherwise an independent variable is whatever column is not one of
#' [summary_columns()]. Two companion columns have to be left out of that
#' by-exclusion test, since each sits next to the column it derives from and
#' would otherwise pass for a second independent variable: `.value`, the
#' `int_plot_html` data column, and `<indep>_original`, which
#' `add_n_to_label()` adds to hold the labels before their `(N = ...)` suffix
#' (#620). The `.side_*` columns that `side_columns` adds to the data of a
#' figure are left out as well (#657), and so is `.x_sort_key`, which places
#' the bars of `cat_plot_html` (#742).
#'
#' @param data A summary, or the data of a plot built from one
#' @return Character vector of column names, empty when there is none
#'
#' @keywords internal
get_indep_col_names <- function(data) {
  cols <- names(data)
  recorded <- attr(data, "saros_indep", exact = TRUE)
  if (is.character(recorded) && all(recorded %in% cols)) {
    return(recorded)
  }
  candidates <- as.character(
    cols[!cols %in% c(summary_columns()$name, ".value")]
  )
  companion <- endsWith(candidates, "_original") &
    sub("_original$", "", candidates) %in% cols
  # `.x_sort_key` places the bars of cat_plot_html (#742)
  candidates[
    !companion &
      !startsWith(candidates, ".side_") &
      candidates != ".x_sort_key"
  ]
}

#' Get the name of the independent variable column
#'
#' @param data Dataset
#' @return Character string with column name, or NULL if not found
#'
#' @keywords internal
get_indep_col_name <- function(data) {
  indep_cols <- get_indep_col_names(data)

  if (length(indep_cols) > 0) {
    return(indep_cols[1]) # Return first independent column
  } else {
    return(NULL)
  }
}

#' Add response category ordering (only useful for long format cat-cat tables)
#'
#' @param data Dataset
#' @param sort_by Sorting method for response categories
#' @return Dataset with .category_order column added
#'
#' @keywords internal
add_category_order <- function(data, sort_by = NULL) {
  if (is.null(sort_by)) {
    # Use existing factor level order
    data$.category_order <- as.integer(data$.category)
  } else if (length(sort_by) == 1 && sort_by %in% unique(data$.category)) {
    # Category-based sorting: put the target category first
    data$.category_order <- ifelse(
      data$.category == sort_by,
      1, # Target category gets priority (first)
      as.integer(data$.category) + 1 # Other categories follow
    )
  } else {
    # Default: use existing factor level order
    data$.category_order <- as.integer(data$.category)
  }

  data
}

#' Apply final arrangement based on order columns
#'
#' @param data Dataset with order columns
#' @return Arranged dataset
#'
#' @keywords internal
apply_final_arrangement <- function(data) {
  data |>
    dplyr::arrange(.data$.dep_order, .data$.indep_order, .data$.category_order)
}

#' Calculate proportion-based ordering for dependent variables
#'
#' @param data Dataset
#' @param method Either ".upper", ".top", etc.
#' @param descend Logical indicating if sorting should be descending
#' @return Numeric vector of ordering values
#'
#' @keywords internal
calculate_proportion_order <- function(data, method, descend = FALSE) {
  # Get the target category based on the method
  target_category <- get_target_categories(data, method)

  # Calculate order based on proportions for the target category/categories
  if (length(target_category) == 1) {
    # Single category - aggregate proportions by variable
    category_summary <-
      data |>
      dplyr::filter(.data$.category == target_category) |>
      dplyr::summarise(
        avg_proportion = mean(.data$.proportion, na.rm = TRUE),
        .by = tidyselect::all_of(".variable_name")
      ) |>
      arrange_with_order(.data$avg_proportion, descend = descend) |> # Asc/Desc order
      dplyr::mutate(order_rank = dplyr::row_number()) |>
      dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))
  } else {
    # Multiple categories - sum their proportions and aggregate by variable
    category_summary <- data |>
      dplyr::filter(.data$.category %in% target_category) |>
      dplyr::summarise(
        sum_proportion = sum(.data$.proportion, na.rm = TRUE),
        .by = tidyselect::all_of(c(".variable_name"))
      ) |>
      arrange_with_order(.data$sum_proportion, descend = descend) |> # Asc/Desc order
      dplyr::mutate(order_rank = dplyr::row_number()) |>
      dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))
  }

  # Join back to original data and extract order ranks
  # Use relationship = "many-to-one" since multiple data rows match one summary row
  data |>
    dplyr::left_join(
      category_summary,
      by = ".variable_name",
      relationship = "many-to-one"
    ) |>
    dplyr::pull(.data$order_rank)
}

#' Calculate ordering based on multiple category values
#'
#' @param data Dataset with .category and .count columns
#' @param category_values Vector of category values to sum (e.g., c("A bit", "A lot"))
#' @param descend Logical indicating if sorting should be descending
#' @return Numeric vector of ordering values
#'
#' @keywords internal
calculate_multiple_category_order <- function(
  data,
  category_values,
  descend = FALSE
) {
  # Filter data to the specified categories and sum their counts by variable
  category_summary <- data |>
    dplyr::filter(.data$.category %in% category_values) |>
    dplyr::summarise(
      sum_count = sum(.data$.count, na.rm = TRUE),
      .by = tidyselect::all_of(".variable_name")
    ) |>
    arrange_with_order(.data$sum_count, descend = descend) |> # Asc/Desc order
    dplyr::mutate(order_rank = dplyr::row_number()) |>
    dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))

  # Join back to original data and extract order ranks
  # Use relationship = "many-to-one" since multiple data rows match one summary row
  data |>
    dplyr::left_join(
      category_summary,
      by = ".variable_name",
      relationship = "many-to-one"
    ) |>
    dplyr::pull(.data$order_rank)
}

#' Calculate ordering based on a specific category value
#'
#' @param data Dataset with .category and .count columns
#' @param category_value The category value to sort by (e.g., "A bit")
#' @param descend Logical indicating if sorting should be descending
#' @return Numeric vector of ordering values
#'
#' @keywords internal
calculate_category_order <- function(data, category_value, descend = FALSE) {
  # Filter data to the specific category and calculate order by .count,
  # summed over the groups of indep: with indep there is a row for each
  # group, and the join below takes one rank per question (#695)
  category_summary <- data |>
    dplyr::filter(.data$.category == category_value) |>
    dplyr::summarise(
      .count = sum(.data$.count, na.rm = TRUE),
      .by = tidyselect::all_of(".variable_name")
    ) |>
    arrange_with_order(.data$.count, descend = descend) |> # Asc/Desc order
    dplyr::mutate(order_rank = dplyr::row_number()) |>
    dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))

  # Join back to original data and extract order ranks
  # Use relationship = "many-to-one" since multiple data rows match one summary row
  data |>
    dplyr::left_join(
      category_summary,
      by = ".variable_name",
      relationship = "many-to-one"
    ) |>
    dplyr::pull(.data$order_rank)
}

#' Calculate ordering based on a specific column value
#'
#' @param data Dataset
#' @param column_name Name of the column to sort by
#' @param descend Logical indicating if sorting should be descending
#' @return Numeric vector of ordering values
#'
#' @keywords internal
calculate_column_order <- function(data, column_name, descend = FALSE) {
  # Group by variable and calculate summary statistic for ordering
  summary_order <- data |>
    dplyr::summarise(
      # Aggregation rule: for .count always use sum across groups; otherwise keep previous max behavior
      order_value = if (identical(column_name, ".count")) {
        sum(.data[[column_name]], na.rm = TRUE)
      } else {
        max(.data[[column_name]], na.rm = TRUE)
      },
      .by = tidyselect::all_of(".variable_name")
    ) |>
    arrange_with_order(.data$order_value, descend = descend) |> # Asc/Desc order
    dplyr::mutate(order_rank = dplyr::row_number()) |>
    dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))

  # Join back to original data and extract order ranks
  # Use relationship = "many-to-one" since multiple data rows match one summary row
  data |>
    dplyr::left_join(
      summary_order,
      by = ".variable_name",
      relationship = "many-to-one"
    ) |>
    dplyr::pull(.data$order_rank)
}

#' Calculate ordering based on .sum_value (for category-based sorting)
#'
#' @param data Dataset with .sum_value column
#' @param descend Logical indicating if sorting should be descending
#' @return Numeric vector of ordering values
#'
#' @keywords internal
calculate_sum_value_order <- function(data, descend = FALSE) {
  # Use .sum_value for ordering (this is pre-calculated in add_collapsed_categories)
  summary_order <- data |>
    dplyr::summarise(
      # Aggregation rule: use sum for sum_value to reflect total contribution
      order_value = sum(.data$.sum_value, na.rm = TRUE),
      .by = tidyselect::all_of(".variable_name")
    ) |>
    arrange_with_order(.data$order_value, descend = descend) |>
    dplyr::mutate(order_rank = dplyr::row_number()) |>
    dplyr::select(tidyselect::all_of(c(".variable_name", "order_rank")))

  # Join back to original data and extract order ranks
  data |>
    dplyr::left_join(summary_order, by = ".variable_name") |>
    dplyr::pull(.data$order_rank)
}

#' Set factor levels based on order columns (for backward compatibility)
#'
#' @param data Dataset with order columns
#' @return Dataset with factor levels set according to order
#'
#' @keywords internal
set_factor_levels_from_order <- function(data) {
  # Set variable label factor levels based on .dep_order
  if (".dep_order" %in% names(data) && is.factor(data$.variable_label)) {
    var_order <-
      data |>
      dplyr::distinct(.data$.variable_label, .data$.dep_order) |>
      dplyr::arrange(.data$.dep_order) |>
      dplyr::pull(.data$.variable_label) |>
      as.character()

    data$.variable_label <- factor(
      data$.variable_label,
      levels = var_order
    )
  }

  # Set category factor levels based on .category_order
  if (".category_order" %in% names(data) && is.factor(data$.category)) {
    # Preserve the original full set of category levels for color consistency
    # When some categories are missing from a subset (e.g., in mesos groups),
    # we must maintain the same level order across all subsets to ensure
    # consistent color mappings in plots
    # Don't reorder the levels - just keep them as originally set
    # This preserves color consistency when full_category_levels was used
    # The .category_order column can still be used for DATA row ordering if needed
    # but shouldn't affect the factor LEVEL order
    # Simply retain existing levels without reordering
    # The data rows will still be arranged by .category_order if that's desired elsewhere
  }

  data
}

#' Calculate independent variable ordering based on a specific category value
#'
#' @param data Dataset with independent variable columns
#' @param category_value The category value to sort by (e.g., "Not at all")
#' @param indep_col Name of the independent variable column
#' @param descend_indep Logical indicating if sorting should be descending
#' @return Numeric vector of ordering values
#'
#' @keywords internal
calculate_indep_category_order <- function(
  data,
  category_value,
  indep_col,
  descend_indep = FALSE
) {
  var_col <- ".variable_name"
  # Filter to the specific category and calculate ordering within each variable
  category_summary <- data |>
    dplyr::filter(.data$.category == category_value) |>
    dplyr::summarise(
      avg_proportion = mean(.data$.proportion, na.rm = TRUE),
      .by = tidyselect::all_of(c(var_col, indep_col))
    ) |>
    dplyr::group_by(.data[[var_col]]) |>
    arrange_with_order(.data$avg_proportion, descend = descend_indep) |>
    dplyr::mutate(order_rank = dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::select(tidyselect::all_of(c(var_col, indep_col, "order_rank")))

  # Join back to original data on both variable and indep columns
  data |>
    dplyr::left_join(
      category_summary,
      by = c(var_col, indep_col),
      relationship = "many-to-one"
    ) |>
    dplyr::pull(.data$order_rank)
}

#' Calculate independent variable ordering based on a specific column value
#'
#' @param data Dataset
#' @param column_name Name of the column to sort by
#' @param indep_col Name of the independent variable column
#' @param descend_indep Logical indicating if sorting should be descending
#' @return Numeric vector of ordering values
#'
#' @keywords internal
calculate_indep_column_order <- function(
  data,
  column_name,
  indep_col,
  descend_indep = FALSE
) {
  var_col <- ".variable_name"
  # Group by variable and independent variable to calculate within-variable ordering
  summary_order <- data |>
    dplyr::summarise(
      order_value = if (
        identical(column_name, ".count") ||
          identical(column_name, ".count_per_indep_group")
      ) {
        sum(.data[[column_name]], na.rm = TRUE)
      } else {
        mean(.data[[column_name]], na.rm = TRUE)
      },
      .by = tidyselect::all_of(c(var_col, indep_col))
    ) |>
    dplyr::group_by(.data[[var_col]]) |>
    arrange_with_order(.data$order_value, descend = descend_indep) |>
    dplyr::mutate(order_rank = dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::select(tidyselect::all_of(c(var_col, indep_col, "order_rank")))

  # Join back to original data on both variable and indep columns
  data |>
    dplyr::left_join(
      summary_order,
      by = c(var_col, indep_col),
      relationship = "many-to-one"
    ) |>
    dplyr::pull(.data$order_rank)
}

#' Calculate independent variable ordering based on position categories
#'
#' @param data Dataset
#' @param method Either ".upper", ".top", etc.
#' @param indep_col Name of the independent variable column
#' @param descend_indep Logical indicating if sorting should be descending
#' @return Numeric vector of ordering values
#'
#' @keywords internal
calculate_indep_proportion_order <- function(
  data,
  method,
  indep_col,
  descend_indep = FALSE
) {
  var_col <- ".variable_name"
  # Get the target category based on the method
  target_category <- get_target_categories(data, method)

  # Calculate order based on proportions for the target category/categories
  if (length(target_category) == 1) {
    calculate_indep_category_order(
      data,
      target_category,
      indep_col,
      descend_indep
    )
  } else {
    # Multiple categories - sum their proportions within each variable
    category_summary <- data |>
      dplyr::filter(.data$.category %in% target_category) |>
      dplyr::summarise(
        sum_proportion = sum(.data$.proportion, na.rm = TRUE),
        .by = tidyselect::all_of(c(var_col, indep_col))
      ) |>
      dplyr::group_by(.data[[var_col]]) |>
      arrange_with_order(.data$sum_proportion, descend = descend_indep) |>
      dplyr::mutate(order_rank = dplyr::row_number()) |>
      dplyr::ungroup() |>
      dplyr::select(tidyselect::all_of(c(var_col, indep_col, "order_rank")))

    # Join back to original data by variable and indep
    data |>
      dplyr::left_join(
        category_summary,
        by = c(var_col, indep_col),
        relationship = "many-to-one"
      ) |>
      dplyr::pull(.data$order_rank)
  }
}

#' Calculate independent variable ordering based on multiple category values
#'
#' @param data Dataset
#' @param category_values Vector of category values to sum
#' @param indep_col Name of the independent variable column
#' @param descend_indep Logical indicating if sorting should be descending
#' @return Numeric vector of ordering values
#'
#' @keywords internal
calculate_indep_sum_value_order <- function(
  data,
  category_values,
  indep_col,
  descend_indep = FALSE
) {
  var_col <- ".variable_name"
  # Sum selected category proportions within each variable and indep
  category_summary <- data |>
    dplyr::filter(.data$.category %in% category_values) |>
    dplyr::summarise(
      sum_proportion = sum(.data$.proportion, na.rm = TRUE),
      .by = tidyselect::all_of(c(var_col, indep_col))
    ) |>
    dplyr::group_by(.data[[var_col]]) |>
    arrange_with_order(.data$sum_proportion, descend = descend_indep) |>
    dplyr::mutate(order_rank = dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::select(tidyselect::all_of(c(var_col, indep_col, "order_rank")))

  # Join back to original data by variable and indep
  data |>
    dplyr::left_join(
      category_summary,
      by = c(var_col, indep_col),
      relationship = "many-to-one"
    ) |>
    dplyr::pull(.data$order_rank)
}

#' Get target categories for positional sorting
#'
#' Uses subset_vector to determine which categories to include based on
#' positional methods like .top, .bottom, .upper, .lower, etc.
#'
#' @param data Dataset with .category column
#' @param method Positional method (.top, .bottom, .upper, .lower, etc.)
#' @return Character vector of target category names
#' @keywords internal
get_target_categories <- function(data, method) {
  # Use the declared factor level order of .category. The helper subset_vector
  # distinguishes positional sets:
  # - .top/.bottom pick the single highest/lowest level
  # - .upper/.lower pick the half above/below the median (odd/even aware)
  # - .mid_upper/.mid_lower include the middle level in upper/lower respectively

  # Only use categories that actually exist in the data
  # This prevents issues when full_category_levels includes absent categories
  all_levels <- levels(data$.category)
  present_categories <- unique(as.character(data$.category))
  all_categories <- all_levels[all_levels %in% present_categories]

  subset_vector(all_categories, method)
}
