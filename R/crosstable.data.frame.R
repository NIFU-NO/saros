crosstable <- function(data, ...) {
  UseMethod("crosstable")
}


# Helper function: Validate column names
crosstable_validate_columns <- function(data, dep, indep) {
  invalid_deps <- dep[!dep %in% colnames(data)]
  if (length(invalid_deps) > 0) {
    cli::cli_abort("Column{?s} {.var {invalid_deps}} {?doesn't/don't} exist.")
  }
  invalid_indeps <- indep[!indep %in% colnames(data)]
  if (length(invalid_indeps) > 0) {
    cli::cli_abort("Column{?s} {.var {invalid_indeps}} {?doesn't/don't} exist.")
  }
}

# Helper function: Add totals for independent variables
#
# Every row is copied into the total group, once per independent variable.
# The copies are marked in `.saros_total_copy`, so that counts of respondents
# can leave them out: they add a bar, not respondents (#625). The marker never
# reaches the output, which selects its columns by name.
crosstable_add_totals <- function(data, indep, translations) {
  if (!".saros_total_copy" %in% names(data)) {
    data$.saros_total_copy <- FALSE
  }
  for (indep_var in indep) {
    data_duplicate <- data
    data_duplicate$.saros_total_copy <- TRUE
    data_duplicate[[indep_var]] <- forcats::fct_na_value_to_level(
      data_duplicate[[indep_var]],
      level = translations$by_total
    )
    levels(data_duplicate[[indep_var]]) <- rep(
      translations$by_total,
      length(levels(data_duplicate[[indep_var]]))
    )

    # Ordered factors combine only when their levels are the same: the rows
    # and their copies both get the levels of the groups, then the total.
    # Before, only the copies had them, so bind_rows() stopped (#733).
    if (is.ordered(data[[indep_var]])) {
      lvls <- unique(c(levels(data[[indep_var]]), translations$by_total))
      levels(data[[indep_var]]) <- lvls
      total_copy <- data_duplicate[[indep_var]]
      data_duplicate[[indep_var]] <- factor(
        as.character(total_copy),
        levels = lvls,
        ordered = TRUE
      )
      attr(data_duplicate[[indep_var]], "label") <- attr(total_copy, "label")
    }

    data <- dplyr::bind_rows(data, data_duplicate)
    for (i in seq_len(ncol(data))) {
      attr(data[[i]], "label") <- attr(data_duplicate[[i]], "label")
    }
  }
  return(data)
}


# Helper function: Prepare data for processing
crosstable_prepare_data <- function(
  data,
  dep_var,
  indep,
  showNA,
  categories_treated_as_na = NULL
) {
  # Only the columns used: each row filter below copies every column kept
  # (#709)
  out <- data[
    ,
    intersect(names(data), c(dep_var, indep, ".saros_total_copy")),
    drop = FALSE
  ]
  names(out)[names(out) == dep_var] <- ".category"
  col <- out$.category

  if (!is.factor(col) && dplyr::n_distinct(col, na.rm = FALSE) <= 10) {
    out$.category <- factor(col)
    col <- out$.category
  }

  # The value each answer has for the mean and median: the level code of a
  # factor, or the number itself. Taken before a missing answer becomes the
  # level "NA" below, so that it stays NA here and is left out of both. Taken
  # from the level code, it counted as the highest category plus one (#680).
  # The categories treated as NA have no value either (#655).
  out$.saros_value <- crosstable_value(col)
  na_like <- as.character(col) %in% categories_treated_as_na
  out$.saros_value[na_like] <- NA_real_

  if (showNA == "always" || (showNA == "ifany" && anyNA(col))) {
    out$.category <- forcats::fct_na_value_to_level(f = col, level = "NA")
  } else {
    out <- out[!is.na(out$.category), , drop = FALSE]
  }
  # The categories treated as NA are shown, or dropped, as NA is. Where NA
  # is shown only if any, they are shown if any: they are categories in the
  # data, so they are there only when someone gave them as answer.
  if (showNA == "never") {
    out <- out[!as.character(out$.category) %in% categories_treated_as_na, , drop = FALSE]
  }

  for (indep_var in indep) {
    indep_col <- out[[indep_var]]
    if (showNA == "always" || (showNA == "ifany" && anyNA(indep_col))) {
      out[[indep_var]] <- forcats::fct_na_value_to_level(
        f = indep_col,
        level = "NA"
      )
    } else {
      out <- vctrs::vec_slice(out, !is.na(out[[indep_var]]))
    }
  }
  return(out)
}

# The value of each answer for the mean and median, from the dependent
# variable before a missing answer is made a level of its own (#680).
#
# INTENTIONAL: as.numeric() on a factor yields the *level codes* (1, 2, 3, ...),
# not the label text. That is exactly what is wanted here — saros summarizes
# ordinal survey scales whose categories are text ("Strongly disagree" ...
# "Strongly agree"), so the mean/median is taken over the ordered positions.
# Do NOT "fix" this by adding as.character() first: that would parse the label
# text and return all-NA for every text-based scale, which is the normal case.
# suppressWarnings() covers the character-column case, where coercion of
# non-numeric labels correctly yields NA. See #577.
crosstable_value <- function(col) {
  suppressWarnings(as.numeric(col))
}

# What `stats::aggregate(x, by, FUN, ...)` gives, row for row, for data
# frames `x` and `by` and a `FUN` that returns one value without a class.
# aggregate() pasted a string for each row to group the rows, which took
# most of the time of crosstable() on large data (#709). Here a number
# does it. The groups are the combinations of values of `by` without NA,
# in the order aggregate() gives them: by the codes of `as.factor()` of
# each column, the last column first. Each group has the first of its rows
# from `by`, and `FUN` gets the values of the group in the order of the
# rows, as split() gives them.
aggregate_rows <- function(x, by, FUN, ...) {
  if (nrow(x) == 0L) {
    cli::cli_abort("No rows to aggregate.")
  }
  keep <- stats::complete.cases(by)
  if (!any(keep)) {
    # No group: leave the shape of that result to aggregate() itself
    return(stats::aggregate(x = x, by = by, FUN = FUN, ...))
  }
  aggregate_kept(x, by, keep, FUN, ...)
}

# What `stats::aggregate(value ~ ., data, FUN, ...)` gives: the rows with
# NA in any column are left out first, as the formula's na.omit does.
aggregate_complete <- function(data, value, FUN, ...) {
  keep <- stats::complete.cases(data)
  if (!any(keep)) {
    cli::cli_abort("No rows to aggregate.")
  }
  aggregate_kept(
    x = data[, value, drop = FALSE],
    by = data[, setdiff(names(data), value), drop = FALSE],
    keep = keep,
    FUN = FUN,
    ...
  )
}

# aggregate_rows() for the rows where `keep` is TRUE, without copying the
# data frames: only the first row of each group is taken from `by`
aggregate_kept <- function(x, by, keep, FUN, ...) {
  all_kept <- all(keep)
  key <- numeric(sum(keep))
  for (col in rev(as.list(by))) {
    codes <- as.factor(if (all_kept) col else col[keep])
    key <- key * nlevels(codes) + (as.integer(codes) - 1)
  }
  keys <- sort(unique(key))
  group <- structure(
    match(key, keys),
    levels = as.character(seq_along(keys)),
    class = "factor"
  )
  first_rows <- which(keep)[match(keys, key)]
  out <- as.data.frame(by, stringsAsFactors = FALSE)[first_rows, , drop = FALSE]
  for (col in names(x)) {
    values <- if (all_kept) x[[col]] else x[[col]][keep]
    values <- lapply(unname(split(values, group)), FUN, ...)
    if (
      any(lengths(values) != 1L) ||
        !all(vapply(values, function(v) is.null(oldClass(v)), logical(1)))
    ) {
      cli::cli_abort(
        "Internal error: {.fn aggregate_rows} needs one value without a class per group."
      )
    }
    out[[length(out) + 1L]] <- unlist(values, recursive = FALSE, use.names = FALSE)
  }
  names(out) <- c(names(by), names(x))
  row.names(out) <- NULL
  out
}

# Helper function: Calculate mean values
crosstable_calculate_means <- function(data, indep) {
  # Over the valid answers only: see crosstable_prepare_data() (#680)
  data$.mean <- data$.saros_value
  tryCatch(
    aggregate_complete(
      data[, c(indep, ".mean"), drop = FALSE],
      value = ".mean",
      FUN = mean,
      na.rm = TRUE
    ),
    error = function(e) {
      cols <- c(indep, ".mean")
      data.frame(matrix(NA, ncol = length(cols), dimnames = list(NULL, cols)))
    }
  )
}

# Helper function: Calculate median values
crosstable_calculate_medians <- function(data, indep) {
  # Over the valid answers only: see crosstable_prepare_data() (#680)
  data$.median <- data$.saros_value
  tryCatch(
    aggregate_complete(
      data[, c(indep, ".median"), drop = FALSE],
      value = ".median",
      FUN = stats::median,
      na.rm = TRUE
    ),
    error = function(e) {
      cols <- c(indep, ".median")
      data.frame(matrix(NA, ncol = length(cols), dimnames = list(NULL, cols)))
    }
  )
}

# Helper function: Calculate proportions
crosstable_calculate_proportions <- function(
  data,
  dep_var,
  fct_lvls,
  indep,
  showNA
) {
  data$.count <- 1L
  summary_prop <- tryCatch(
    aggregate_rows(
      x = data.frame(x = data$.count),
      by = data[, c(indep, ".category"), drop = FALSE],
      FUN = length
    ),
    error = function(e) {
      cols <- c(indep, ".category")
      data.frame(matrix(NA, ncol = length(cols), dimnames = list(NULL, cols)))
    }
  )
  names(summary_prop)[ncol(summary_prop)] <- ".count"

  # Summaries per dep variable (e.g. b_1, b_2): the respondents behind it.
  # Summing `.count` would count each of them again in the total group when
  # `totals = TRUE` -- once per independent variable (#625).
  originals <- if (".saros_total_copy" %in% names(data)) {
    !data$.saros_total_copy
  } else {
    rep(TRUE, nrow(data))
  }
  summary_prop[[".count_per_dep"]] <- sum(stats::complete.cases(
    data[originals, c(indep, ".category"), drop = FALSE]
  ))

  # Summaries per indep group (e.g. males, females)
  grouped_count <- tryCatch(
    aggregate_rows(
      x = data.frame(x = summary_prop$.count),
      by = summary_prop[, indep, drop = FALSE],
      FUN = sum,
      na.rm = TRUE
    ),
    error = function(e) {
      data.frame(matrix(
        NA,
        ncol = max(c(1, length(indep))),
        dimnames = list(NULL, indep)
      ))
    }
  )
  names(grouped_count)[ncol(grouped_count)] <- ".count_per_indep_group"
  summary_prop <- merge(summary_prop, grouped_count, by = indep)
  summary_prop$.proportion <- summary_prop$.count /
    summary_prop[[".count_per_indep_group"]]

  summary_prop$.category <- factor(
    x = summary_prop$.category,
    levels = fct_lvls,
    exclude = character()
  )
  # The standard errors are left to new_saros_summary(), which fills them
  # with NA (#714)
  summary_prop
}

# Helper function: Merge summaries
crosstable_merge_summaries <- function(
  summary_prop,
  summary_mean,
  summary_median,
  indep
) {
  if (length(indep) > 0) {
    common_cols <- intersect(colnames(summary_prop), colnames(summary_mean))
    if (length(common_cols) == 0) {
      cli::cli_abort("Internal error in `crosstable_merge_summaries`")
    }
    out <- dplyr::left_join(summary_prop, summary_mean, by = common_cols)
    common_cols <- intersect(colnames(out), colnames(summary_median))
    out <- dplyr::left_join(out, summary_median, by = common_cols)
  } else {
    out <- cbind(
      summary_prop,
      summary_mean,
      summary_median[, ".median", drop = FALSE]
    )
  }
  out
}

# Helper function: Finalize variable output. `position` is the column of
# the variable in the data the caller got, which may have more columns
# than `data` (#709).
crosstable_finalize_variable_output <- function(
  out,
  dep_var,
  data,
  position = match(dep_var, colnames(data))
) {
  out$.variable_name <- dep_var
  out$.variable_position <- position
  out$.variable_label <- unname(get_raw_labels(data = data, col_pos = dep_var))

  out
}


# Helper function: Process a single dependent variable
crosstable_process_dep <- function(
  data,
  dep_var,
  indep,
  showNA,
  call,
  categories_treated_as_na = NULL,
  position = match(dep_var, colnames(data))
) {
  out <- crosstable_prepare_data(
    data,
    dep_var,
    indep,
    showNA,
    categories_treated_as_na = categories_treated_as_na
  )
  if (nrow(out) == 0) {
    return(crosstable_empty_output(
      dep_var,
      indep,
      data = data,
      position = position
    ))
  }

  # Preserve original factor levels from source data to ensure unused levels
  # are retained (e.g., for legends), otherwise fall back to observed levels
  fct_lvls <- if (is.factor(data[[dep_var]])) {
    levels(data[[dep_var]])
  } else if (is.factor(out[[".category"]])) {
    levels(out[[".category"]])
  } else {
    sort(unique(out[[".category"]]))
  }
  # Dropped with showNA = "never", as NA is (#655)
  if (showNA == "never") {
    fct_lvls <- setdiff(fct_lvls, categories_treated_as_na)
  }

  #out <- out[rlang::inject(order(!!!out[, c(indep, ".category"), drop = FALSE])), , drop = FALSE]
  summary_mean <- crosstable_calculate_means(data = out, indep = indep)
  summary_prop <- crosstable_calculate_proportions(
    data = out,
    dep_var = dep_var,
    fct_lvls = fct_lvls,
    indep = indep,
    showNA = showNA
  )
  summary_median <- crosstable_calculate_medians(
    data = out,
    indep = indep
  )

  merged_output <- crosstable_merge_summaries(
    summary_prop = summary_prop,
    summary_mean = summary_mean,
    summary_median = summary_median,
    indep = indep
  )
  crosstable_finalize_variable_output(
    out = merged_output,
    dep_var = dep_var,
    data = data,
    position = position
  )
}


# Helper function: Generate crosstables for dependent variables
crosstable_loop_over_deps <- function(
  data,
  dep_cols,
  indep,
  showNA,
  call,
  categories_treated_as_na = NULL,
  positions = stats::setNames(match(dep_cols, colnames(data)), dep_cols)
) {
  lapply(stats::setNames(dep_cols, dep_cols), function(dep_var) {
    crosstable_process_dep(
      data,
      dep_var,
      indep,
      showNA,
      call,
      categories_treated_as_na = categories_treated_as_na,
      position = positions[[dep_var]]
    )
  })
}

# Helper function: Return empty output. The statistics are NA, filled in by
# new_saros_summary() (#714).
crosstable_empty_output <- function(
  dep_var,
  indep,
  data,
  position = match(dep_var, colnames(data))
) {
  out <- data.frame(
    .variable_name = dep_var,
    .variable_position = position,
    .variable_label = unname(get_raw_labels(data = data, col_pos = dep_var))
  )
  out[, indep] <- NA_character_
  new_saros_summary(out, indep)
}

# Helper function: Finalize entire output
crosstable_finalize_output <- function(output, indep, indep_labels, dep_cols) {
  # Each with the columns of a summary, in their order, so that they bind.
  # Survey data keeps `.count_respondents`, the respondents in the cell, where
  # `.count` is weighted (#685).
  output <- lapply(output, new_saros_summary, indep = indep)
  result <- do.call(rbind, output)
  for (indep_var in indep) {
    attr(result[[indep_var]], "label") <- indep_labels[[indep_var]]
  }

  result <- dplyr::arrange(
    result,
    dplyr::pick(tidyselect::all_of(c(".variable_name", indep, ".category")))
  )
  rownames(result) <- NULL
  attr(result, "saros_indep") <- as.character(indep)
  result
}


#' @export
crosstable.data.frame <- function(
  data,
  dep = colnames(data),
  indep = NULL,
  showNA = eval(formals(makeme)$showNA),
  totals = eval(formals(makeme)$totals),
  translations = eval(formals(makeme)$translations),
  categories_treated_as_na = NULL,
  ...,
  call = rlang::caller_env()
) {
  # Validate inputs
  showNA <- rlang::arg_match(
    showNA,
    values = eval(formals(makeme)$showNA),
    error_call = call
  )

  crosstable_validate_columns(data, dep, indep)

  # Prepare dependent and independent variable labels
  indep_labels <- get_raw_labels(data = data, col_pos = indep)
  dep_cols <- setdiff(dep, indep)
  if (length(dep_cols) == 0) {
    return()
  }

  # The columns of the variables in the data as given, or in the data of
  # makeme() for a crowd's data (#745)
  positions <- stats::setNames(column_positions(data, dep_cols), dep_cols)

  # Handle totals for independent variables. Only the columns used: the
  # totals copy every column, once for each indep (#709).
  if (length(indep) > 0 && isTRUE(totals)) {
    used <- intersect(colnames(data), c(dep_cols, indep, ".saros_total_copy"))
    data <- crosstable_add_totals(
      data[, used, drop = FALSE],
      indep,
      translations
    )
  }

  # Generate crosstables for each dependent variable
  output <- crosstable_loop_over_deps(
    data,
    dep_cols,
    indep,
    showNA,
    call,
    categories_treated_as_na = categories_treated_as_na,
    positions = positions
  )

  # Combine and arrange results
  result <- crosstable_finalize_output(output, indep, indep_labels, dep_cols)
  return(result)
}


#' @export
crosstable.tbl_df <- crosstable.data.frame
