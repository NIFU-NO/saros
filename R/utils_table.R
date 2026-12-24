# Table Utility Functions
# Common helper functions used across make_content table methods

#' Setup table data from dots
#'
#' Common setup logic for table functions including data extraction and early return
#'
#' @param dots List from rlang::list2(...)
#' @return List with data and should_return flag
#' @keywords internal
setup_table_data <- function(dots) {
  out <- dots$data_summary

  if (nrow(out) == 0) {
    return(list(data = data.frame(), should_return = TRUE))
  }

  list(data = out, should_return = FALSE)
}

#' Process categorical data for showNA settings
#'
#' Handle NA categories based on showNA parameter for categorical tables
#'
#' @param data Data frame with .category column
#' @param dots List with showNA and indep settings
#' @return Processed data frame
#' @keywords internal
process_categorical_na <- function(data, dots) {
  # Handle empty category levels
  levels(data[[".category"]])[
    levels(data[[".category"]]) == ""
  ] <- NA_character_

  if (dots$showNA == "never") {
    # Remove NA values
    data[[".category"]] <- forcats::fct_na_level_to_value(data[[".category"]])
    data <- data[!is.na(data[[".category"]]), , drop = FALSE]

    for (ind in dots$indep) {
      data[[ind]] <- forcats::fct_na_level_to_value(data[[ind]])
      data <- data[!is.na(data[[ind]]), , drop = FALSE]
    }
  } else {
    # Convert NA values to "NA" level
    data[[".category"]] <- forcats::fct_na_value_to_level(
      data[[".category"]],
      level = "NA"
    )
    for (ind in dots$indep) {
      data[[ind]] <- forcats::fct_na_value_to_level(data[[ind]], level = "NA")
    }
    # fct_na_value_to_level() adds the level "NA" whether or not a value is
    # missing, and the table had an empty NA column with "ifany" (#739)
    if (identical(dots$showNA, "ifany")) {
      data[[".category"]] <- drop_unused_na_level(data[[".category"]])
      for (ind in dots$indep) {
        data[[ind]] <- drop_unused_na_level(data[[ind]])
      }
    }
  }

  data
}

# The level "NA" of a factor, dropped when no value has it
drop_unused_na_level <- function(x) {
  if ("NA" %in% levels(x) && !"NA" %in% as.character(x)) {
    x <- forcats::fct_drop(x, only = "NA")
  }
  x
}

#' Get independent variable labels
#'
#' Process independent variable labels with consistent logic across table functions
#'
#' @param dots List from rlang::list2(...)
#' @return Character vector of processed labels
#' @keywords internal
get_indep_labels <- function(dots) {
  if (length(dots$indep) == 0) {
    return(character())
  }

  indep_label <- get_raw_labels(data = dots$data, col_pos = dots$indep)
  indep_label <- get_main_question(
    indep_label,
    label_separator = dots$label_separator,
    warn_multiple = TRUE
  )
  indep_label <- unique(indep_label)

  if (length(indep_label) > 0 && nchar(indep_label[1]) == 0) {
    indep_label <- dots$indep[1]
  }

  indep_label
}

#' Determine variable column basis
#'
#' Consistent logic for determining whether to use .variable_label or .variable_name
#'
#' @param data_summary Data frame with variable information
#' @return String indicating column to use as basis
#' @keywords internal
determine_variable_basis <- function(data_summary) {
  if (all(!is.na(data_summary[[".variable_label"]]))) {
    ".variable_label"
  } else {
    cli::cli_warn(
      "No variable labels found for {.var {sort(unique(data_summary[['.variable_name']]))}}. Using variable names."
    )
    ".variable_name"
  }
}

#' Process main question and extract suffixes
#'
#' Handle label separation and suffix extraction for table functions
#'
#' @param data Data frame to process
#' @param dots List from rlang::list2(...)
#' @param col_basis Current column basis (.variable_label or .variable_name)
#' @return List with processed data, main_question, and updated col_basis
#' @keywords internal
process_main_question_and_suffixes <- function(data, dots, col_basis) {
  main_question <- ""

  if (
    !is.null(dots$label_separator) &&
      nchar(dots$label_separator) > 0 &&
      col_basis == ".variable_label"
  ) {
    # Extract main question
    main_question <- if (
      !is.null(dots$main_question) && nchar(dots$main_question) > 0
    ) {
      dots$main_question
    } else if (".variable_label_prefix" %in% colnames(data)) {
      as.character(unique(data[[".variable_label_prefix"]]))[1]
    } else {
      ""
    }

    # Extract suffixes if we have a main question
    if (nchar(main_question) > 0) {
      data[[".variable_label_suffix"]] <- keep_subitem(
        fct = data[[".variable_label"]],
        label_separator = dots$label_separator,
        ordered = is.ordered(data[[".variable_label"]]),
        call = rlang::caller_env()
      )
      col_basis <- ".variable_label_suffix"
    }
  }

  list(
    data = data,
    main_question = main_question,
    col_basis = col_basis
  )
}

# Whether the main question can head the column of the questions: all rows share
# it, and no other column has that heading. gt and dplyr stop at two columns
# with the same name (NIFU-NO/saros.base#209).
main_question_can_be_header <- function(main_question, dots, other_headings) {
  if (
    !isTRUE(dots$table_main_question_as_header) ||
      !rlang::is_string(main_question) ||
      !isTRUE(nzchar(main_question)) ||
      main_question %in% other_headings
  ) {
    return(FALSE)
  }
  # `main_question` holds several questions joined into one text, so they are
  # counted from the labels of the variables in the table
  shown <- unique(as.character(dots$data_summary[[".variable_name"]]))
  questions <- get_main_question(
    get_raw_labels(dots$data, col_pos = intersect(shown, colnames(dots$data))),
    label_separator = dots$label_separator,
    warn_multiple = FALSE,
    collapse = NULL
  )
  length(questions) <= 1
}

#' Get standard column renaming function
#'
#' Standardized column renaming logic for table functions
#'
#' @param main_question Main question for header
#' @param use_header Whether to use main question as header
#' @param column_mappings Named list of additional column mappings
#' @param translations The `translations` of [makeme()], for the headings;
#'   `NULL` for its defaults
#' @return Function for renaming columns
#' @keywords internal
get_standard_column_renamer <- function(
  main_question = "",
  use_header = FALSE,
  column_mappings = NULL,
  translations = NULL
) {
  translations <- translations_or_default(translations)
  function(col) {
    # Handle variable label columns
    if (
      col %in% c(".variable_label", ".variable_label_suffix", ".variable_name")
    ) {
      return(
        if (use_header && nchar(main_question) > 0) {
          main_question
        } else if (is_heading(translations$table_heading_variable)) {
          translations$table_heading_variable
        } else {
          ".variable_label"
        }
      )
    }

    # A count of a category treated as NA has the category as its heading
    # (#656)
    if (is_na_count_column(col)) {
      return(sub("^\\.na_count_", "", col))
    }

    # Standard statistical columns, with the headings of `translations`
    # (#666)
    standard_mappings <- table_heading_mappings(translations)

    # Combine with custom mappings if provided
    all_mappings <- c(standard_mappings, column_mappings)

    # Return mapped name if it exists, otherwise return original
    if (col %in% names(all_mappings)) {
      all_mappings[[col]]
    } else {
      col
    }
  }
}

#' Round numeric statistics
#'
#' Apply rounding to numeric statistical columns
#'
#' @param data Data frame to process
#' @param digits Number of decimal places
#' @param translations The `translations` of [makeme()], whose headings
#'   name the columns to round; `NULL` for its defaults
#' @return Data frame with rounded numeric columns
#' @keywords internal
round_numeric_stats <- function(data, digits, translations = NULL) {
  stat_cols <- c(".mean", ".mean_se", ".median", "mean", "sd", "median", "mad", "iqr", "min", "max")
  numeric_cols <- c(
    # As translated (#666)
    unname(table_heading_mappings(translations_or_default(translations))[
      stat_cols
    ]),
    # Original column names
    ".mean",
    ".mean_se",
    ".median",
    "mean",
    "sd",
    "median",
    "mad",
    "iqr",
    "min",
    "max",
    # Renamed column names
    "Mean",
    "Mean_SE",
    "Median",
    "SD",
    "MAD",
    "IQR",
    "Min",
    "Max"
  )

  for (col in intersect(numeric_cols, colnames(data))) {
    data[[col]] <- round(data[[col]], digits = digits)
  }

  data
}

#' Arrange output data by prespecified orders
#'
#' Standard data arrangement for table functions
#'
#' @param data Data frame to arrange
#' @param col_basis Column to use as primary sort
#' @param indep_vars Independent variable columns
#' @return Arranged data frame
#' @keywords internal
arrange_table_data <- function(data, col_basis, indep_vars = NULL) {
  # Use explicit order columns if available (new centralized sorting)
  if (".dep_order" %in% names(data)) {
    # Primary sort by dependent variable order, then indep and category order
    return(dplyr::arrange(
      data,
      .data$.dep_order,
      .data$.indep_order,
      .data$.category_order
    ))
  }

  # Preserve factor level order for the primary sort column, which is the
  # order the sorting functions set.
  primary <- if (is.factor(data[[col_basis]])) {
    rlang::expr(as.integer(.data[[!!col_basis]]))
  } else {
    rlang::expr(.data[[!!col_basis]])
  }

  # An integer summary carries `.indep_order` but no `.dep_order`, so the
  # dependent variables keep the order they already have while the independent
  # categories follow `sort_indep_by` (#608). Without it, fall back to the raw
  # indep values as before.
  secondary <- if (".indep_order" %in% names(data)) {
    rlang::expr(.data$.indep_order)
  } else if (length(indep_vars) > 0) {
    rlang::expr(.data[[!!indep_vars[1]]])
  }

  dplyr::arrange(data, !!!Filter(Negate(is.null), list(primary, secondary)))
}

#' Process data with standard table operations
#'
#' Apply column selection, renaming, and independent variable handling
#'
#' @param data Data frame to process
#' @param col_basis Column basis for variables
#' @param indep_vars Independent variable columns
#' @param indep_label Independent variable labels
#' @param main_question Main question for headers
#' @param use_header Whether to use main question as header
#' @param stat_columns Statistical columns to include
#' @param column_mappings Additional column mappings
#' @param translations The `translations` of [makeme()], for the headings
#' @return Processed data frame
#' @keywords internal
process_table_data <- function(
  data,
  col_basis,
  indep_vars = NULL,
  indep_label = character(),
  main_question = "",
  use_header = FALSE,
  stat_columns = NULL,
  column_mappings = NULL,
  translations = NULL
) {
  # Select relevant columns
  if (is.null(stat_columns)) {
    stat_columns <- c(
      "n",
      "n_valid",
      "n_miss",
      ".count",
      ".mean",
      ".mean_se",
      ".median",
      "mean",
      "sd",
      "median",
      "mad",
      "iqr",
      "min",
      "max"
    )
  }

  output_cols <- c(
    col_basis,
    indep_vars,
    intersect(stat_columns, colnames(data))
  )
  data <- data[, output_cols, drop = FALSE]

  # Rename columns
  colnames(data) <- vapply(
    colnames(data),
    get_standard_column_renamer(
      main_question,
      use_header,
      column_mappings,
      translations = translations
    ),
    character(1)
  )

  # Handle independent variable naming conflicts
  if (
    length(indep_vars) > 0 &&
      length(indep_label) > 0 &&
      nchar(indep_label[1]) > 0
  ) {
    current_var_col_name <- colnames(data)[1]

    final_indep_name <- if (indep_label[1] == current_var_col_name) {
      paste0(indep_label[1], " (indep)")
    } else {
      indep_label[1]
    }

    data <- dplyr::rename_with(
      data,
      .cols = tidyselect::all_of(indep_vars),
      .fn = ~final_indep_name
    )
  }

  data
}

# The `translations` of makeme(), or its defaults
translations_or_default <- function(translations) {
  merge_translations(
    translations %||% list(),
    default = eval(formals(makeme)$translations)
  )
}

# A translated heading: a string that is not NA. NA keeps the name as it is
is_heading <- function(x) {
  rlang::is_string(x) && !is.na(x)
}

# The headings of the statistics in the tables, from `translations` (#666)
table_heading_mappings <- function(translations) {
  c(
    "n" = translations$table_heading_n,
    "n_valid" = translations$table_heading_n_valid,
    "n_miss" = translations$table_heading_n_missing,
    ".count" = translations$table_heading_n,
    ".mean" = translations$table_heading_mean,
    ".mean_se" = translations$table_heading_mean_se,
    ".median" = translations$table_heading_median,
    "mean" = translations$table_heading_mean,
    "sd" = translations$table_heading_sd,
    "median" = translations$table_heading_median,
    "mad" = translations$table_heading_mad,
    "iqr" = translations$table_heading_iqr,
    "min" = translations$table_heading_min,
    "max" = translations$table_heading_max
  )
}

# The keys of `table_columns` (#656), in their default order
int_table_column_keys <- function() {
  c(
    "n",
    "n_valid",
    "n_missing",
    "categories_treated_as_na",
    "mean",
    "sd",
    "median",
    "mad",
    "iqr",
    "min",
    "max"
  )
}

# The columns of the summary that int_table_html shows, in their order: those
# of `table_columns`, or all of them, the minimum and maximum only with
# `show_extremes` (#778). `data_cols` are the columns of the
# summary, for the counts of the categories treated as NA.
int_table_stat_columns <- function(
  table_columns = NULL,
  data_cols = character(),
  categories_treated_as_na = NULL,
  show_extremes = FALSE
) {
  na_counts <- intersect(
    na_count_column(as.character(categories_treated_as_na)),
    data_cols
  )
  if (is.null(table_columns)) {
    return(c(
      "n",
      "n_valid",
      "n_miss",
      na_counts,
      ".count",
      ".mean",
      ".mean_se",
      ".median",
      "mean",
      "sd",
      "median",
      "mad",
      "iqr",
      if (show_extremes) c("min", "max")
    ))
  }
  unlist(lapply(table_columns, function(key) {
    switch(
      key,
      n_missing = "n_miss",
      categories_treated_as_na = na_counts,
      key
    )
  }))
}
