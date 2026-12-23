#' Resolve Variable Overlaps Between Dependent and Independent Variables
#'
#' Internal helper function that handles cases where variables are selected for
#' both dependent and independent roles. Automatically removes overlapping variables
#' from the dependent list and provides user feedback.
#'
#' @param dep Character vector of dependent variable names
#' @param indep Character vector of independent variable names
#'
#' @return Character vector of dependent variable names with overlaps removed
#'
#' @details
#' If overlapping variables are found:
#' - Informs user about the overlap via cli::cli_inform()
#' - Removes overlapping variables from dep vector
#' - Throws error if no dependent variables remain after removal
#'
#' @keywords internal
resolve_variable_overlaps <- function(dep, indep) {
  if (length(indep) > 0 && length(dep) > 0) {
    overlapping_vars <- intersect(dep, indep)
    if (length(overlapping_vars) > 0) {
      cli::cli_inform(c(
        "i" = "Variables {.var {overlapping_vars}} were selected for both dep and indep.",
        "i" = "Automatically excluding them from dep to prevent conflicts."
      ))
      dep <- setdiff(dep, indep)

      # Check if we have any dep variables left
      if (length(dep) == 0) {
        cli::cli_abort(c(
          "x" = "After removing overlapping variables, no dependent variables remain.",
          "i" = "Please adjust your dep selection to exclude indep variables, e.g., {.code dep = c(where(~is.factor(.x)), -{indep})}"
        ))
      }
    }
  }
  dep
}

#' Auto-Detect Appropriate Output Type Based on Variable Types
#'
#' Internal helper function that determines the most appropriate output type
#' based on the classes of dependent and independent variables.
#'
#' @param data Data frame to analyze
#' @param dep Character vector of dependent variable names
#' @param indep Character vector of independent variable names (can be NULL/empty)
#'
#' @return Character string with the detected type:
#'   - `"int_plot_html"` for numeric/integer dependent variables
#'   - `"chr_table_html"` for single character dependent variable
#'   - `"cat_plot_html"` for factor/ordered dependent variables or multiple character variables
#'
#' @keywords internal
auto_detect_makeme_type <- function(data, dep, indep = NULL) {
  # Detect types of dependent variables
  dep_types <- vapply(
    dep,
    function(v) class(data[[v]])[1],
    character(1),
    USE.NAMES = FALSE
  )

  integerish_types <- c("integer", "numeric", "double")
  categorical_types <- c("factor", "ordered", "logical", "character")
  unsupported_types <- c(
    "Date",
    "POSIXct",
    "POSIXt",
    "list",
    "complex"
  )

  # Check if all deps are numeric/integer
  if (all(dep_types %in% integerish_types)) {
    return("int_plot_html")
  }

  # Check for single character variable - use chr_table_html
  if (length(dep) == 1 && dep_types[1] == "character") {
    return("chr_table_html")
  }

  # Check if all deps are categorical (factor/ordered/character)
  if (all(dep_types %in% categorical_types)) {
    return("cat_plot_html")
  }

  # Mixed types - provide informative error
  numeric_vars <- dep[dep_types %in% integerish_types]
  categorical_vars <- dep[dep_types %in% categorical_types]
  unsupported_vars <- dep[dep_types %in% unsupported_types]

  has_numeric <- length(numeric_vars) > 0
  has_categorical <- length(categorical_vars) > 0
  has_unsupported <- length(unsupported_vars) > 0

  cli::cli_abort(c(
    "x" = "Cannot auto-detect type: dependent variables have mixed types.",
    if (has_numeric) {
      c("i" = "Numeric variables: {.val {numeric_vars}}")
    } else {
      NULL
    },
    if (has_categorical) {
      c("i" = "Categorical variables: {.val {categorical_vars}}")
    } else {
      NULL
    },
    if (has_unsupported) {
      c("i" = "Unsupported variables: {.val {unsupported_vars}}")
    } else {
      NULL
    },
    if (has_numeric || has_categorical) {
      c(
        "!" = "Please specify {.arg type} explicitly:",
        if (has_numeric) {
          c(" " = "- Use {.code type = 'int_plot_html'} for numeric variables")
        } else {
          NULL
        },
        if (has_categorical) {
          c(
            " " = "- Use {.code type = 'cat_plot_html'} for categorical variables"
          )
        } else {
          NULL
        }
      )
    } else {
      NULL
    }
  ))
}

#' Normalize Multi-Choice Arguments to Single Values
#'
#' Internal helper function that ensures makeme arguments that might be vectors
#' are normalized to single values by taking the first element.
#'
#' @param args List of makeme function arguments
#' @param data Data frame being analyzed (needed for auto type detection)
#'
#' @return Modified args list with normalized single-value arguments:
#'   - `showNA`: First element of showNA vector
#'   - `data_label`: First element of data_label vector
#'   - `data_label_position`: First element of data_label_position vector
#'   - `type`: Auto-detected type if "auto", otherwise first element of evaluated type expression
#'
#' @keywords internal
normalize_makeme_arguments <- function(args, data = NULL) {
  args$showNA <- args$showNA[1]
  args$data_label <- args$data_label[1]
  args$data_label_position <- args$data_label_position[1]
  args$sort_dep_difference <- args$sort_dep_difference[1]
  args$theme_score <- args$theme_score[1]
  args$cycle_display <- args$cycle_display[1]

  # Handle type - auto-detect if "auto"
  type_value <- eval(args$type)[1]
  if (identical(type_value, "auto")) {
    if (is.null(data)) {
      cli::cli_abort(c(
        "x" = "Cannot auto-detect type without data.",
        "i" = "This is an internal error - please report it."
      ))
    }
    args$type <- auto_detect_makeme_type(data, args$dep, args$indep)
  } else {
    args$type <- type_value
  }

  args
}

#' Perform Type-Specific Validation Checks
#'
#' Internal helper function that validates arguments based on the specific
#' output type requested. Different types have different constraints.
#'
#' @param args List of makeme function arguments
#' @param data Data frame being analyzed
#' @param indep Character vector of independent variable names
#' @param dep_pos Named integer vector of dependent variable positions
#'
#' @return NULL (function used for side effects - validation errors)
#'
#' @details
#' Current type-specific validations:
#' - `chr_table_html`: Requires exactly one dependent variable
#'
#' @keywords internal
validate_type_specific_constraints <- function(args, data, indep, dep_pos) {
  # chr_table_html only supports single dependent variable
  if (args$type %in% c("chr_table_html") && length(args$dep) > 1) {
    cli::cli_abort(c(
      "x" = "`type = 'chr_table_html'` only supports a single dependent variable.",
      "i" = "You supplied {length(args$dep)} dependent variables."
    ))
  }

  # Some types require additional validation checks
  if (!args$type %in% .saros.env$types_skip_multiple_indep_validation) {
    check_multiple_indep(data, indep = {{ indep }})
    check_category_pairs(data = data, cols_pos = c(dep_pos))
  }

  invisible(TRUE)
}

#' Validate Variable Type Compatibility with Requested Output Type
#'
#' Checks that the dependent variable types are compatible with the requested
#' output type. For example, categorical types (\code{cat_plot_*},
#' \code{cat_table_*}) require factor/ordered/character variables, not
#' numeric/integer.
#'
#' @param type Character string of the requested output type
#' @param dep_types Character vector of classes for dependent variables
#' @param dep_names Character vector of dependent variable names
#'
#' @return NULL (function used for side effects - validation errors)
#'
#' @keywords internal
validate_type_variable_compatibility <- function(type, dep_types, dep_names) {
  is_cat_type <- grepl("^cat_", type)
  is_int_type <- grepl("^int_", type)

  numeric_classes <- c("integer", "numeric", "double")
  categorical_classes <- c("factor", "ordered", "character", "logical")

  if (is_cat_type && any(dep_types %in% numeric_classes)) {
    bad_vars <- dep_names[dep_types %in% numeric_classes]
    bad_types <- dep_types[dep_types %in% numeric_classes]
    n_bad <- length(bad_vars)
    cli::cli_abort(c(
      "x" = "{.arg type} = {.val {type}} expects categorical variables (factor, ordered, character, logical), but received {cli::qty(n_bad)} numeric variable{?s}.",
      "i" = "{cli::qty(n_bad)} Numeric variable{?s}: {.var {bad_vars}} ({bad_types}).",
      "i" = "Use {.code type = 'int_plot_html'} or {.code type = 'int_table_html'} for numeric variables, or convert them to factors first."
    ))
  }

  # int_table_html takes ordered factors too, by their level codes (#656)
  if (type == "int_table_html") {
    categorical_classes <- setdiff(categorical_classes, "ordered")
  }
  if (is_int_type && any(dep_types %in% categorical_classes)) {
    bad_vars <- dep_names[dep_types %in% categorical_classes]
    bad_types <- dep_types[dep_types %in% categorical_classes]
    n_bad <- length(bad_vars)
    expected <- if (type == "int_table_html") {
      "numeric variables (integer, numeric, double) or ordered factors"
    } else {
      "numeric variables (integer, numeric, double)"
    }
    cli::cli_abort(c(
      "x" = "{.arg type} = {.val {type}} expects {expected}, but received {cli::qty(n_bad)} categorical variable{?s}.",
      "i" = "{cli::qty(n_bad)} Categorical variable{?s}: {.var {bad_vars}} ({bad_types}).",
      "i" = if (type == "int_table_html") {
        "For a scale question, make it an ordered factor, e.g. with {.code factor(x, levels = ..., ordered = TRUE)}. Or use {.code type = 'cat_table_html'}."
      } else {
        "Use {.code type = 'cat_plot_html'} or {.code type = 'cat_table_html'} for categorical variables."
      }
    ))
  }

  invisible(NULL)
}

#' Validate the Type of the Independent Variable
#'
#' The tables and plots group the dependent variables by the categories of
#' `indep`, so `indep` must be a factor, an ordered factor or a character
#' vector. `sigtest_table_html` runs a test for each pair instead, and takes
#' other classes too: two numeric variables get Spearman's rank correlation
#' (#718).
#'
#' @param type Character string of the requested output type
#' @param variable_types List from [detect_variable_types()].
#' @param dep_names,indep_names Character vectors of the variable names.
#'
#' @return NULL (function used for side effects - validation errors)
#'
#' @keywords internal
validate_indep_type <- function(type, variable_types, dep_names, indep_names) {
  indep_types <- variable_types$indep
  bad <- !indep_types %in% c("factor", "ordered", "character")
  if (!any(bad)) {
    return(invisible(NULL))
  }
  numeric_classes <- c("integer", "numeric", "double")
  both_numeric <- all(variable_types$dep %in% numeric_classes) &&
    all(indep_types[bad] %in% numeric_classes)
  if (identical(type, "sigtest_table_html")) {
    return(invisible(NULL))
  }

  dep_desc <- paste0("`", dep_names, "` (", variable_types$dep, ")")
  indep_desc <- paste0("`", indep_names, "` (", indep_types, ")")
  bad_indep <- indep_names[bad]
  if (both_numeric) {
    cli::cli_abort(c(
      "x" = "{.fn makeme} cannot yet show a numeric {.arg dep} by a numeric {.arg indep}.",
      "i" = "{.arg dep}: {dep_desc}.",
      "i" = "{.arg indep}: {indep_desc}.",
      "i" = "Plots for two numeric variables are planned, see {.url https://github.com/NIFU-NO/saros/issues/344}.",
      "i" = "To compare groups, make {.var {bad_indep}} a factor first, for example with {.fn cut}."
    ))
  }
  cli::cli_abort(c(
    "x" = "{.arg indep} must be a factor or a character vector.",
    "i" = "{.arg indep}: {indep_desc}.",
    "i" = "{.arg dep}: {dep_desc}.",
    "i" = "Make {.var {bad_indep}} a factor first, for example with {.fn factor}, or with {.fn cut} for numbers."
  ))
}

#' Detect Variable Types for Dependent and Independent Variables
#'
#' Internal helper function that examines the class of variables in the subset
#' data to determine their types (factor, numeric, character, etc.).
#'
#' @param subset_data Data frame subset containing the relevant variables
#' @param dep_crwd Character vector of dependent variable names for current crowd
#' @param indep_crwd Character vector of independent variable names for current crowd
#'
#' @return List with two elements:
#'   - `dep`: Character vector of classes for dependent variables
#'   - `indep`: Character vector of classes for independent variables (empty if none)
#'
#' @keywords internal
detect_variable_types <- function(subset_data, dep_crwd, indep_crwd) {
  variable_type_dep <- vapply(
    dep_crwd,
    function(v) class(subset_data[[v]])[1],
    character(1),
    USE.NAMES = FALSE
  )
  variable_type_indep <- if (length(indep_crwd) > 0) {
    vapply(
      indep_crwd,
      function(v) class(subset_data[[v]])[1],
      character(1),
      USE.NAMES = FALSE
    )
  } else {
    character(0)
  }

  list(
    dep = variable_type_dep,
    indep = variable_type_indep
  )
}

#' Compute Full Category Levels from Unfiltered Data
#'
#' Internal helper function that computes the complete set of category levels
#' from the full unfiltered dataset. This ensures consistent color assignments
#' across all crowd groups when using mesos_var/mesos_group filtering.
#'
#' @param data Full unfiltered data frame
#' @param dep Character vector of dependent variable names
#' @param showNA Character indicating whether to include NA as a level
#'
#' @return Character vector of all category levels across all dep variables,
#'   or NULL if not applicable
#'
#' @keywords internal
compute_full_category_levels <- function(
  data,
  dep,
  showNA = "ifany",
  categories_treated_as_na = NULL
) {
  # No questions, as when `dep_first_n` found none to choose from (#661)
  if (length(dep) == 0) {
    return(NULL)
  }

  # Check if all dep variables are categorical
  dep_types <- vapply(
    dep,
    function(v) class(data[[v]])[1],
    character(1)
  )

  # Only compute for factor/ordered variables (not character)
  # Character variables don't need consistent factor levels across crowds
  # since they're typically used in tables without color mappings
  if (!all(dep_types %in% c("factor", "ordered"))) {
    return(NULL) # Not applicable for non-factor variables
  }

  # Use get_common_levels to find all unique levels across dep variables
  full_levels <- get_common_levels(data = data, col_pos = dep)

  # Handle NA based on showNA setting
  if (
    showNA == "always" ||
      (showNA == "ifany" &&
        any(vapply(dep, function(v) anyNA(data[[v]]), logical(1))))
  ) {
    if (!"NA" %in% full_levels) {
      full_levels <- c(full_levels, "NA")
    }
  }

  # The categories treated as NA go where NA goes: with showNA = "never" they
  # are dropped from the output, so from its levels too (#655)
  if (showNA == "never") {
    full_levels <- setdiff(full_levels, categories_treated_as_na)
  }

  full_levels
}

#' Generate Appropriate Data Summary Based on Variable Types
#'
#' Internal helper function that routes to the appropriate data summarization
#' function based on the detected variable types (categorical vs continuous).
#'
#' @param variable_types List with dep and indep variable type information
#' @param subset_data Data frame subset for the current crowd
#' @param dep_crwd Character vector of dependent variable names for current crowd
#' @param indep_crwd Character vector of independent variable names for current crowd
#' @param args List of makeme function arguments
#' @param full_category_levels Optional pre-computed full category levels for consistency
#' @param ... Additional arguments passed to summarization functions
#' @param survey For survey data, the design as a `tbl_svy`, with the rows of
#'   `subset_data`. The categorical summary is taken from it, weighted.
#'
#' @return Data summary object (type depends on variable types):
#'   - For integer/numeric dep + factor/character indep: calls summarize_int_cat_data()
#'   - For factor/character dep: calls summarize_cat_cat_data()
#'   - For mixed types: throws error
#'
#' @keywords internal
generate_data_summary <- function(
  variable_types,
  subset_data,
  dep_crwd,
  indep_crwd,
  args,
  full_category_levels = NULL,
  ...,
  survey = NULL
) {
  # Future: switch or S3
  # int_table_html summarises ordered factors as numbers too (#656)
  int_classes <- c("integer", "numeric")
  if (identical(args$type, "int_table_html")) {
    int_classes <- c(int_classes, "ordered")
  }
  if (
    all(variable_types$dep %in% int_classes) &&
      (all(variable_types$indep %in% c("factor", "ordered", "character")) ||
        length(indep_crwd) == 0)
  ) {
    summarize_int_cat_data(
      data = subset_data,
      dep = dep_crwd,
      indep = indep_crwd,
      sort_indep_by = args$sort_indep_by,
      descend_indep = args$descend_indep,
      categories_treated_as_na = args$categories_treated_as_na,
      ...
    )
  } else if (all(variable_types$dep %in% c("factor", "ordered", "character"))) {
    summarize_cat_cat_data(
      # Weighted, from the design, for survey data (#685)
      data = survey %||% subset_data,
      dep = dep_crwd,
      indep = indep_crwd,
      ...,
      label_separator = args$label_separator,
      showNA = args$showNA,
      totals = args$totals,
      sort_dep_by = args$sort_dep_by,
      sort_indep_by = args$sort_indep_by,
      descend = args$descend,
      descend_indep = args$descend_indep,
      data_label = args$data_label,
      digits = args$digits,
      add_n_to_dep_label = args$add_n_to_dep_label,
      add_n_to_indep_label = args$add_n_to_indep_label,
      add_n_to_label = args$add_n_to_label,
      add_n_to_category = args$add_n_to_category,
      hide_label_if_prop_below = args$hide_label_if_prop_below,
      data_label_decimal_symbol = args$data_label_decimal_symbol,
      categories_treated_as_na = args$categories_treated_as_na,
      labels_always_at_bottom = args$labels_always_at_bottom,
      labels_always_at_top = args$labels_always_at_top,
      translations = args$translations,
      full_category_levels = full_category_levels
    )
  } else {
    dep_desc <- paste0("`", dep_crwd, "` (", variable_types$dep, ")")
    indep_desc <- paste0("`", indep_crwd, "` (", variable_types$indep, ")")
    mixed <- any(variable_types$dep %in% c("integer", "numeric", "double")) &&
      any(variable_types$dep %in% c("factor", "ordered", "character"))
    cli::cli_abort(c(
      "x" = "{.fn makeme} cannot summarise these variables together.",
      "i" = "{.arg dep}: {dep_desc}.",
      "i" = if (length(indep_crwd) > 0) "{.arg indep}: {indep_desc}.",
      "i" = if (mixed) {
        "Numeric and categorical {.arg dep} variables need separate {.fn makeme} calls."
      }
    ))
  }
}

#' Reorder Crowd Array Based on Hide Settings
#'
#' Internal helper function that reorders the crowd array to prioritize crowds
#' specified in hide_for_all_crowds_if_hidden_for_crowd, ensuring they are
#' processed first to determine variable exclusions early.
#'
#' @param crowd Character vector of crowd identifiers
#' @param hide_for_all_crowds_if_hidden_for_crowd Character vector of crowd identifiers
#'   that should be processed first to determine global exclusions
#'
#' @return Character vector with reordered crowd identifiers:
#'   - Priority crowds first (those in hide_for_all_crowds_if_hidden_for_crowd)
#'   - Remaining crowds after
#'
#' @keywords internal
reorder_crowd_array <- function(
  crowd,
  hide_for_all_crowds_if_hidden_for_crowd
) {
  # Set hide_for_all_crowds_if_hidden_for_crowd first to get its excluded variables early
  # This only happens if hide_for_all_crowds_if_hidden_for_crowd are in the set of crowd.
  c(
    hide_for_all_crowds_if_hidden_for_crowd[
      hide_for_all_crowds_if_hidden_for_crowd %in% crowd
    ],
    crowd[
      !crowd %in%
        hide_for_all_crowds_if_hidden_for_crowd[
          hide_for_all_crowds_if_hidden_for_crowd %in% crowd
        ]
    ]
  )
}

#' Initialize Crowd-Based Filtering Data Structures
#'
#' Internal helper function that sets up the data structures needed for
#' crowd-based filtering and processing of variables and categories.
#'
#' @param crowd Character vector of crowd identifiers
#' @param args List of makeme function arguments
#' @param call The call to name in an error
#'
#' @return List with four named elements:
#'   - `kept_cols_list`: Named list of kept column information for each crowd
#'   - `omitted_cols_list`: Named list of omitted variables for each crowd
#'   - `kept_indep_cats_list`: Named list of kept independent categories for each crowd
#'   - `hidden_list`: Named list, for each crowd, of a data frame with the
#'     rule that hides each omitted variable, its threshold and the value
#'     observed, for the hide log (#665)
#'
#' @details
#' For each crowd, this function calls keep_cols() and keep_indep_cats() to
#' determine which variables and categories should be retained based on the
#' various hiding criteria (NA values, sample sizes, etc.).
#'
#' When `crowd` has `"others"` but not `"target"`, the lists also have an
#' element for the target, which the others follow (#649). The target is not
#' shown for it.
#'
#' @keywords internal
initialize_crowd_filtering <- function(crowd, args, call = rlang::caller_env()) {
  # The others follow the target (#622), also when the target is not asked
  # for (#649). Otherwise `crowd = "others"`, or `c("others", "all")`, showed
  # the others next to a hidden target, and the two outputs together gave
  # its result away. The target's filtering is worked out so that the others
  # can leave out what it leaves out; it is not shown.
  # The parent follows the target in the same way (#658).
  if (any(c("others", "parent") %in% crowd) && !"target" %in% crowd) {
    crowd <- c(crowd, "target")
  }
  kept_cols_list <- rlang::set_names(
    vector(mode = "list", length = length(crowd)),
    crowd
  )
  omitted_cols_list <- rlang::set_names(
    vector(mode = "list", length = length(crowd)),
    crowd
  )
  kept_indep_cats_list <- rlang::set_names(
    vector(mode = "list", length = length(crowd)),
    crowd
  )
  hidden_list <- rlang::set_names(
    vector(mode = "list", length = length(crowd)),
    crowd
  )

  for (crwd in names(kept_cols_list)) {
    kept_cols_tmp <-
      keep_cols(
        data = args$data,
        dep = args$dep,
        indep = args$indep,
        crowd = crwd,
        mesos_var = args$mesos_var,
        mesos_group = args$mesos_group,
        hide_for_crowd_if_valid_n_below = args$hide_for_crowd_if_valid_n_below,
        hide_for_crowd_if_category_k_below = args$hide_for_crowd_if_category_k_below,
        hide_for_crowd_if_category_n_below = args$hide_for_crowd_if_category_n_below,
        hide_for_crowd_if_cell_n_below = args$hide_for_crowd_if_cell_n_below,
        hide_for_crowd_if_indep_n_below = args$hide_for_crowd_if_indep_n_below,
        hide_for_crowd_if_other_answers_n_below = args$hide_for_crowd_if_other_answers_n_below,
        categories_treated_as_na = args$categories_treated_as_na,
        hide_for_crowd_if_valid_prop_below = args$hide_for_crowd_if_valid_prop_below,
        hide_prop_numerator = args$hide_prop_numerator,
        hide_prop_denominator = args$hide_prop_denominator,
        hide_for_crowd_if_units_below = args$hide_for_crowd_if_units_below,
        hide_for_crowd_if_unit_coverage_below = args$hide_for_crowd_if_unit_coverage_below,
        hide_coverage_unit_var = args$hide_coverage_unit_var,
        hide_coverage_units = args$hide_coverage_units,
        hide_coverage_unit_min_n = args$hide_coverage_unit_min_n,
        mesos_parent_var = args$mesos_parent_var,
        parent_includes_target = args$parent_includes_target,
        # These types list the values one by one, numeric ones too (#516)
        numeric_as_categories = any(
          args[["type"]] %in% c("chr_table_html", "chr_table_docx")
        ),
        count_missing_indep = shows_missing_indep(args),
        call = call
      )
    omitted_cols_list[[crwd]] <- kept_cols_tmp[["omitted_vars"]]
    hidden_list[[crwd]] <- kept_cols_tmp[["hidden"]]

    kept_indep_cats_list[[crwd]] <-
      keep_indep_cats(
        data = kept_cols_tmp[["data"]],
        indep = args$indep
      )
  }

  list(
    kept_cols_list = kept_cols_list,
    omitted_cols_list = omitted_cols_list,
    kept_indep_cats_list = kept_indep_cats_list,
    hidden_list = hidden_list
  )
}

#' Process Independent Categories for Global Hiding Logic
#'
#' Internal helper function that applies global hiding logic to independent
#' variable categories based on the hide_for_all_crowds_if_hidden_for_crowd setting.
#'
#' @param kept_indep_cats_list Named list of kept independent categories for each crowd
#' @param hide_for_all_crowds_if_hidden_for_crowd Character vector of crowd identifiers
#'   that determine global category exclusions. Only those that are also among
#'   the computed crowds, the names of `kept_indep_cats_list`, take part (#628).
#'
#' @return Modified kept_indep_cats_list with global hiding logic applied:
#'   - For crowds not in hide_for_all_crowds_if_hidden_for_crowd: only categories
#'     that were kept in the priority crowds are retained
#'   - For priority crowds: original category lists are preserved
#'   - When none of the named crowds was computed, every list is preserved
#'
#' @keywords internal
process_global_indep_categories <- function(
  kept_indep_cats_list,
  hide_for_all_crowds_if_hidden_for_crowd
) {
  # Only a crowd that was computed has kept categories to go by. One that is
  # not in `crowd` -- typically "target" set globally, in a chunk that uses
  # the default crowd = "all" -- contributed nothing, which hid every category
  # from every other crowd and left the output empty (#628).
  deciding_crowds <- intersect(
    as.character(hide_for_all_crowds_if_hidden_for_crowd),
    names(kept_indep_cats_list)
  )
  lapply(rlang::set_names(names(kept_indep_cats_list)), function(crwd) {
    lapply(
      rlang::set_names(names(kept_indep_cats_list[[crwd]])),
      function(x) {
        if (length(deciding_crowds) > 0 && !crwd %in% deciding_crowds) {
          kept_globally <-
            kept_indep_cats_list[deciding_crowds] |>
            unlist() |>
            unique()

          kept_indep_cats_list[[crwd]][[x]][
            kept_indep_cats_list[[crwd]][[x]] %in%
              kept_globally
          ]
        } else {
          kept_indep_cats_list[[crwd]][[x]]
        }
      }
    )
  })
}

#' Process Data for a Single Crowd
#'
#' Internal helper function that handles the complete processing pipeline
#' for a single crowd, from data filtering to final output generation.
#'
#' @param crwd Character string identifying the current crowd
#' @param args List of makeme function arguments
#' @param omitted_cols_list Named list of omitted variables for each crowd
#' @param kept_indep_cats_list Named list of kept independent categories for each crowd
#' @param data Data frame being analyzed
#' @param mesos_var Mesos-level grouping variable
#' @param mesos_group Specific mesos group identifier
#' @param full_category_levels Optional pre-computed full category levels for consistency
#' @param ... Additional arguments passed to data summarization functions
#' @param survey For survey data, the whole design as a `tbl_svy`, whose rows
#'   are the rows of `data`. The crowd's rows are taken from it.
#'
#' @return Final output object for the crowd, or NULL if no data remains:
#'   - Plot, table, or other analysis object depending on type
#'   - NULL if crowd has no valid data after filtering
#'
#' @details
#' Complete processing pipeline:
#' - Calculates omitted variables for the crowd; the others crowd also omits
#'   whatever the target crowd omits (#622)
#' - Filters data by crowd membership and variable exclusions
#' - Applies independent category filtering if enabled
#' - Detects variable types and generates data summary
#' - Performs validation and post-processing
#' - Generates final output via make_content()
#'
#' @keywords internal
process_crowd_data <- function(
  crwd,
  args,
  omitted_cols_list,
  kept_indep_cats_list,
  data,
  mesos_var,
  mesos_group,
  full_category_levels = NULL,
  ...,
  survey = NULL
) {
  crowd <- crowd_subset(
    crwd,
    args,
    omitted_cols_list,
    kept_indep_cats_list,
    data,
    mesos_var,
    mesos_group,
    survey = survey
  )
  if (is.null(crowd)) {
    return(NULL)
  }
  dep_crwd <- crowd$dep
  indep_crwd <- crowd$indep
  subset_data <- crowd$data

  if (is_theme_type(args$type)) {
    # The scores of the themes, worked out for every crowd at once so that
    # a theme hidden for one crowd can be hidden for those that follow it
    # (#660)
    args$data_summary <- args$theme_summaries[[crwd]]
    if (is.null(args$data_summary) || nrow(args$data_summary) == 0) {
      return(NULL)
    }
    args$main_question <- ""
  } else {
    args$data_summary <- crowd_data_summary(
      crowd,
      args,
      full_category_levels = full_category_levels,
      ...
    )
    # The questions kept by `dep_first_n` and `dep_last_n`, or sorted by
    # `sort_dep_reference`, in the order they were chosen in (#661)
    if (!is.null(args$dep_rank)) {
      args$data_summary <- apply_dep_rank(
        args$data_summary,
        args$dep_rank,
        args
      )
    }

    # Set main question
    args$main_question <- get_main_question(
      as.character(unique(args$data_summary[[".variable_label_prefix"]])),
      label_separator = args$label_separator
    )

    # Check for duplicated label suffixes
    check_no_duplicated_label_suffix(
      data_summary = args$data_summary,
      error_on_duplicates = args$error_on_duplicates
    )

    # Post-process data summary if needed
    if (!args$type %in% .saros.env$types_skip_factor_processing) {
      args$data_summary <- process_indep_factor_levels(
        data = args$data_summary,
        indep = indep_crwd
      )
    }

    # The values of the columns beside the bars (#657)
    if (!is.null(args$side_columns)) {
      args$side_values <- side_column_values(crowd, args$data_summary, args)
    }
  }

  # Prepare arguments for this crowd
  args_crwd <- args
  args_crwd$data <- subset_data # Use filtered data for this crowd
  args_crwd$dep <- dep_crwd
  args_crwd$indep <- indep_crwd
  # A Word document for each crowd, named after it (#735)
  if (!is.null(args$docx_path) && length(args$crowd) > 1) {
    args_crwd$docx_path <- docx_crowd_path(args$docx_path, crwd)
  }

  # Generate final output
  out <- suppressPackageStartupMessages(
    rlang::exec(
      make_content,
      type = args_crwd$type,
      !!!args_crwd[!names(args_crwd) %in% c("type")]
    )
  )
  # The dependent variables this crowd shows, for `record_hidden` (#668).
  # process_all_crowds() takes the attribute off again.
  if (isTRUE(args$record_hidden) && !is.null(out)) {
    attr(out, "saros_dep_shown") <- dep_crwd
  }
  out
}

#' The Rows and Questions of a Crowd
#'
#' Internal helper of [process_crowd_data()], and of [choose_dep()], which
#' needs the summary of a crowd before the output is made (#661).
#'
#' @inheritParams process_crowd_data
#' @param quiet Whether to leave out the warnings about a crowd without
#'   data and about questions without valid answers.
#'
#' @return `NULL` when the crowd has no data or no question to show, else a
#'   list of
#'   - `data`: the crowd's rows, with the columns of [crowd_columns()]
#'     that are not omitted questions
#'   - `survey`: for survey data, the design of the same rows, else `NULL`
#'   - `dep`, `indep`: the dependent and independent variables
#'   - `crowd`: the crowd
#'
#' @keywords internal
crowd_subset <- function(
  crwd,
  args,
  omitted_cols_list,
  kept_indep_cats_list,
  data,
  mesos_var,
  mesos_group,
  survey = NULL,
  quiet = FALSE
) {
  omitted_vars_crwd <- omitted_cols_list[c(
    crwd,
    linked_crowds(crwd, args, names(omitted_cols_list))
  )] |>
    unlist() |>
    unique()

  # Get variables for this crowd
  dep_crwd <- args$dep[!args$dep %in% omitted_vars_crwd]
  if (length(dep_crwd) == 0) {
    return(NULL) # Skip this crowd if no dep variables remain
  }

  indep_crwd <- args$indep
  if (length(indep_crwd) == 0) {
    indep_crwd <- NULL
  }

  # The rows of this crowd, with the indep categories it keeps
  keep_rows <- makeme_keep_rows(
    data = data,
    crwd = crwd,
    mesos_var = mesos_var,
    mesos_group = mesos_group,
    mesos_parent_var = args$mesos_parent_var,
    parent_includes_target = args$parent_includes_target
  )
  if (isTRUE(args$hide_indep_cat_for_all_crowds_if_hidden_for_crowd)) {
    for (x in indep_crwd) {
      keep_rows <- keep_rows &
        as.character(data[[x]]) %in% kept_indep_cats_list[[crwd]][[x]]
    }
  }

  # Create subset data for this crowd, with the columns that the arguments
  # name. Each crowd copied every column of the data that the hide rules
  # kept, used or not (#745).
  keep_cols <- setdiff(
    crowd_columns(args, dep_crwd, indep_crwd),
    omitted_vars_crwd
  )
  subset_data <- dplyr::filter(
    args$data[, colnames(args$data) %in% keep_cols, drop = FALSE],
    keep_rows
  )
  # `.variable_position` is the column of a question in the data of makeme()
  attr(subset_data, "saros_column_positions") <- stats::setNames(
    match(colnames(subset_data), colnames(args$data)),
    colnames(subset_data)
  )
  # The same rows of a survey design, which keeps the whole design for the
  # standard errors (#685). srvyr::filter() and not `[`, which drops the
  # variable labels.
  if (!is.null(survey)) {
    survey_rows <- rep_len(keep_rows, nrow(data)) %in% TRUE
    survey <- srvyr::filter(survey, !!survey_rows)
  }

  # Check if we have data left
  if (nrow(subset_data) == 0) {
    indep_msg <- if (is.character(args$indep)) {
      paste0("indep=", cli::ansi_collapse(args$indep))
    }

    if (!quiet) {
      cli::cli_warn(c(
        "No data left to make you {.arg {args$type}} with dep={.arg {args$dep}}, {.arg {indep_msg}}, crowd={.arg {crwd}}.",
        i = "Skipping."
      ))
    }
    return(NULL)
  }

  # Drop dep variables that have all-NA values in the subset
  all_na_deps <- vapply(
    dep_crwd,
    function(v) all(is.na(subset_data[[v]])),
    logical(1)
  )
  if (any(all_na_deps)) {
    dropped <- dep_crwd[all_na_deps]
    if (!quiet) {
      cli::cli_warn(c(
        "Dropping {cli::qty(dropped)} variable{?s} with no non-NA data: {.var {dropped}}.",
        i = "All values are NA after applying crowd, indep, and category filters."
      ))
    }
    dep_crwd <- dep_crwd[!all_na_deps]
    if (length(dep_crwd) == 0) {
      return(NULL)
    }
  }

  list(
    data = subset_data,
    survey = survey,
    dep = dep_crwd,
    indep = indep_crwd,
    crowd = crwd
  )
}

#' The Columns of a Crowd's Data
#'
#' The data of each crowd, which [make_content()] gets as `data`, holds the
#' columns that the arguments of [makeme()] name and no others (#745).
#'
#' @param args List of makeme function arguments.
#' @param dep,indep The dependent and independent variables of the crowd.
#'
#' @return A character vector of column names.
#'
#' @keywords internal
crowd_columns <- function(args, dep, indep) {
  unique(c(
    dep,
    indep,
    args[["mesos_var"]],
    args[["mesos_parent_var"]],
    args[["cycle_var"]],
    args[["hide_coverage_unit_var"]]
  ))
}

#' The Columns of Variables in the Data of makeme()
#'
#' A crowd's data holds only some of the columns of the data given to
#' [makeme()] (#745), and keeps their positions there in the attribute
#' `saros_column_positions`, for `.variable_position`. Other data has no such
#' attribute, and the positions are those of its own columns.
#'
#' @param data A data frame.
#' @param vars Character vector of column names.
#'
#' @return An integer vector of positions, `NA` for a name not found.
#'
#' @keywords internal
column_positions <- function(data, vars) {
  positions <- attr(data, "saros_column_positions")
  if (is.null(positions)) {
    return(match(vars, colnames(data)))
  }
  unname(positions[match(vars, names(positions))])
}

#' The Crowds Whose Hidden Questions a Crowd Hides Too
#'
#' A variable hidden for a crowd named in
#' `hide_for_all_crowds_if_hidden_for_crowd` is hidden for every crowd. The
#' others and the parent are tied to the target regardless: without the
#' target's result there is nothing for them to be compared with (#622,
#' #658).
#'
#' @param crwd The crowd.
#' @param args List of makeme function arguments.
#' @param computed The crowds filtered.
#'
#' @return A character vector of crowds.
#'
#' @keywords internal
linked_crowds <- function(crwd, args, computed) {
  linked <- args$hide_for_all_crowds_if_hidden_for_crowd
  if (crwd %in% c("others", "parent") && "target" %in% computed) {
    linked <- c(linked, "target")
  }
  linked
}

#' The Data Summary of a Crowd
#'
#' @param crowd A list from [crowd_subset()].
#' @inheritParams process_crowd_data
#'
#' @return The data summary, from [generate_data_summary()].
#'
#' @keywords internal
crowd_data_summary <- function(crowd, args, full_category_levels = NULL, ...) {
  # Detect variable types and generate data summary
  variable_types <- detect_variable_types(crowd$data, crowd$dep, crowd$indep)

  # Validate that variable types are compatible with the requested output type
  validate_type_variable_compatibility(args$type, variable_types$dep, crowd$dep)
  # A numeric indep gave misleading errors further down (#716)
  validate_indep_type(args$type, variable_types, crowd$dep, crowd$indep)

  # sigtest_table_html tests a numeric indep without groups, and reads the
  # summary only for the order of the groups of an indep. A numeric indep is
  # left out of it, which could not summarise a numeric dep by it (#718).
  indep <- crowd$indep
  if (identical(args$type, "sigtest_table_html") && length(indep) > 0) {
    grouped <- !variable_types$indep %in% c("integer", "numeric", "double")
    indep <- indep[grouped]
    variable_types$indep <- variable_types$indep[grouped]
    if (length(indep) == 0) {
      indep <- NULL
    }
  }

  summary <- generate_data_summary(
    variable_types,
    crowd$data,
    crowd$dep,
    indep,
    args,
    full_category_levels = full_category_levels,
    ...,
    survey = crowd$survey
  )
  # The previous cycle, where it cannot be compared or is hidden (#659)
  if (cycles_on(args)) {
    summary <- drop_previous_cycle(
      summary,
      args$cycle_dropped[[crowd$crowd]],
      args
    )
    summary <- panel_cycle_order(summary, args)
  }
  summary
}

# Helper function: Process output results and apply transformations
#' Setup and Validate Makeme Arguments
#'
#' Internal helper function that performs final argument setup and validation
#' before processing. Consolidates variable resolution, normalization, and validation.
#'
#' @param args List of makeme function arguments
#' @param data Data frame being analyzed
#' @param dep_pos Named integer vector of dependent variable positions
#' @param indep_pos Named integer vector of independent variable positions
#' @param indep Independent variable selection (for validation)
#'
#' @return Modified and validated args list ready for processing:
#'   - Variable names resolved from positions
#'   - Overlaps between dep and indep resolved
#'   - Multi-choice arguments normalized
#'   - All validation checks passed
#'   - Crowd array reordered for optimal processing
#'
#' @keywords internal
setup_and_validate_makeme_args <- function(
  args,
  data,
  dep_pos,
  indep_pos,
  indep
) {
  args$data <- data # reinsert after check_options
  args$dep <- names(dep_pos)
  args$indep <- names(indep_pos)

  # Remove indep variables from dep to prevent overlap conflicts
  args$dep <- resolve_variable_overlaps(args$dep, args$indep)

  # Normalize multi-choice arguments to single values
  args <- normalize_makeme_arguments(args, data)

  # Stops on an invalid argument, with the error attributed to makeme() (#641)
  validate_makeme_options(params = args, call = rlang::caller_env())

  # Thresholds named by variable (#662)
  args <- resolve_thresholds(args, data, call = rlang::caller_env())

  # The decimal places of a theme score (#660)
  if (is_theme_type(args$type) && is.null(args$digits)) {
    args$digits <- if (identical(args$theme_score, "share")) 0 else 1
  }

  # The decimal places, where they depend on the data label (#653)
  args$digits <- resolve_digits(
    args$digits,
    args$data_label,
    call = rlang::caller_env()
  )

  # The direction of the questions, where it depends on the sort (#740)
  # args[[ ]], not args$: a NULL setting is not in `args`, and `$` would
  # match `descend_indep` partially
  args$descend <- resolve_descend(args[["descend"]], args$sort_dep_by)

  # Perform type-specific validation checks
  validate_type_specific_constraints(args, data, {{ indep }}, dep_pos)

  # The first and last questions, and the crowd that chooses them, taken
  # before the crowds are reordered (#661)
  check_dep_lists(args, call = rlang::caller_env())
  args$dep_lists_crowd <- dep_lists_crowd(args)

  # The questions of the themes (#660)
  args <- check_themes(args, data, call = rlang::caller_env())

  # Columns beside the bars (#657)
  check_side_columns(args, call = rlang::caller_env())

  # Two survey cycles (#659)
  check_cycles(args, call = rlang::caller_env())

  # Reorder crowd array and initialize crowd-based filtering
  args$crowd <- reorder_crowd_array(
    args$crowd,
    args$hide_for_all_crowds_if_hidden_for_crowd
  )

  args
}

#' Decimal Places for the Data Label
#'
#' Internal helper for `makeme(digits = )` (#653). With `NULL`, the default,
#' a proportion gets 2 decimal places and every other data label 0: with 0,
#' every proportion rounded to 0 or 1. A number is used as given, with a
#' warning when it is below 2 for a proportion.
#'
#' @param digits `NULL` or a whole number, as validated.
#' @param data_label The data label, a single string.
#' @param call The environment to attribute the warning to.
#'
#' @return A whole number.
#'
#' @keywords internal
resolve_digits <- function(digits, data_label, call = rlang::caller_env()) {
  is_proportion <- identical(data_label, "proportion")
  if (is.null(digits)) {
    return(if (is_proportion) 2 else 0)
  }
  if (is_proportion && digits < 2) {
    cli::cli_warn(
      c(
        "{.code digits = {digits}} rounds every proportion to {if (digits == 0) 'a whole number' else 'one decimal place'}.",
        "i" = "Leave {.arg digits} out to get 2 decimal places for {.code data_label = \"proportion\"}."
      ),
      call = call
    )
  }
  digits
}

#' The Direction of the Questions
#'
#' Internal helper for `makeme(descend = )` (#740). With `NULL`, the default,
#' the questions sorted by `".variable_position"`, `".variable_label"` or
#' `".variable_name"` come in the order of the data or from A to Z, and those
#' sorted by a value, such as `".top"` or the sum of categories, come largest
#' first. Until #740 the default was `TRUE` for every sort, which put the
#' last question first.
#'
#' @param descend `NULL`, `TRUE` or `FALSE`, as validated.
#' @param sort_dep_by The sort of the questions, set by now.
#'
#' @return `TRUE` or `FALSE`.
#'
#' @keywords internal
resolve_descend <- function(descend, sort_dep_by) {
  if (!is.null(descend)) {
    return(descend)
  }
  identity_sorts <- c(".variable_position", ".variable_label", ".variable_name")
  !(length(sort_dep_by) > 0 && all(sort_dep_by %in% identity_sorts))
}

#' Process All Crowds and Generate Output
#'
#' Internal helper function that iterates through all crowd identifiers
#' and generates the appropriate output for each crowd.
#'
#' @param args Validated list of makeme function arguments
#' @param omitted_cols_list Named list of omitted variables for each crowd
#' @param kept_indep_cats_list Named list of kept independent categories for each crowd
#' @param data Data frame being analyzed
#' @param mesos_var Mesos-level grouping variable
#' @param mesos_group Specific mesos group identifier
#' @param ... Additional arguments passed to process_crowd_data
#' @param survey For survey data, the design as a `tbl_svy`, whose rows are
#'   the rows of `data`; `NULL` otherwise.
#'
#' @return Named list of crowd outputs:
#'   - Each element corresponds to one crowd identifier
#'   - Content depends on the specific makeme type requested
#'   - May contain plots, tables, or other analysis objects
#'
#' @keywords internal
process_all_crowds <- function(
  args,
  omitted_cols_list,
  kept_indep_cats_list,
  data,
  mesos_var,
  mesos_group,
  ...,
  survey = NULL
) {
  out <- rlang::set_names(
    vector(mode = "list", length = length(args$crowd)),
    args$crowd
  )
  shown <- out

  # Compute full category levels from unfiltered data for consistency across crowds
  # This ensures that all crowd plots use the same color mapping
  full_category_levels <- compute_full_category_levels(
    data = data,
    dep = args$dep,
    showNA = args$showNA,
    categories_treated_as_na = args$categories_treated_as_na
  )

  # The target is processed before the others, whose output is dropped
  # altogether when the target produced none (#622). `out` keeps the order
  # of `crowd`.
  target_requested <- "target" %in% names(out)
  target_empty <- FALSE
  for (crwd in unique(c(intersect("target", names(out)), names(out)))) {
    result <- if (
      crwd %in% c("others", "parent") && target_requested && target_empty
    ) {
      NULL
    } else {
      process_crowd_data(
        crwd,
        args,
        omitted_cols_list,
        kept_indep_cats_list,
        data,
        mesos_var,
        mesos_group,
        full_category_levels = full_category_levels,
        ...,
        survey = survey
      )
    }
    if (crwd == "target") {
      target_empty <- is.null(result)
    }
    if (isTRUE(args$record_hidden) && !is.null(result)) {
      shown[[crwd]] <- attr(result, "saros_dep_shown", exact = TRUE)
      attr(result, "saros_dep_shown") <- NULL
    }
    out[[crwd]] <- result
  }

  # For `record_hidden`, what each crowd shows; a crowd with no output shows
  # nothing. process_output_results() turns it into the record (#668).
  if (isTRUE(args$record_hidden)) {
    attr(out, "saros_dep_shown") <- shown
  }
  out
}

#' Process Output Results
#'
#' Internal helper function that performs final processing of makeme output,
#' including crowd renaming, NULL removal, and output simplification.
#'
#' @param out Named list of crowd outputs from process_all_crowds
#' @param args List of makeme function arguments (for translations,
#'   simplify_output and crowd)
#'
#' @return Processed output in final form:
#'   - Crowds renamed according to translations if provided
#'   - NULL results removed
#'   - Empty data.frame returned if no valid results
#'   - Single element extracted if simplify_output=TRUE and a single crowd
#'     was asked for
#'   - Otherwise returns the named list, also when it holds one element
#'
#' @keywords internal
process_output_results <- function(out, args) {
  # The record of `record_hidden`, built before the crowds are renamed and
  # the empty ones removed (#668).
  record <- NULL
  if (isTRUE(args$record_hidden)) {
    record <- hidden_record(attr(out, "saros_dep_shown", exact = TRUE), args)
    attr(out, "saros_dep_shown") <- NULL
  }

  # Rename crowds based on translations
  for (crwd in names(out)) {
    if (rlang::is_string(args$translations[[paste0("crowd_", crwd)]])) {
      names(out)[names(out) == crwd] <- args$translations[[paste0(
        "crowd_",
        crwd
      )]]
    }
  }

  # Remove NULL results
  out <- out[!vapply(out, is.null, logical(1))]

  # Simplify output if requested, and only for a call that asked for a single
  # crowd. A call for several crowds keeps its list also when the hiding
  # rules leave one crowd, so that the shape of the result does not depend on
  # the data (#645). `out` cannot tell the two apart: a crowd with nothing to
  # show is already gone from it.
  several_crowds <- length(unique(args$crowd)) > 1
  if (isTRUE(args$simplify_output) && !several_crowds && length(out) == 1) {
    add_hidden_record(out[[1]], record)
  } else if (length(out) == 0) {
    invisible(add_hidden_record(data.frame(), record))
  } else {
    add_hidden_record(out, record)
  }
}

#' Record of the Hidden Dependent Variables
#'
#' Internal helper for `makeme(record_hidden = TRUE)` (#668). Works out, for
#' each crowd that was asked for, the dependent variables it does not show,
#' and keeps what [hidden_note()] needs to write about them.
#'
#' @param shown Named list, one element per crowd identifier: the dependent
#'   variables the crowd shows, or `NULL` when it shows nothing.
#' @param args List of makeme function arguments.
#'
#' @return A list with
#'   - `crowd`: the crowd names as in the output, named by crowd identifier
#'   - `dep`: the dependent variables asked for
#'   - `label`: the label of each, as the output shows it, named by variable
#'   - `hidden`: per crowd identifier, the dependent variables not shown
#'   - `note`, `note_some_prefix`, `note_some_suffix`: the texts from
#'     `translations`
#'
#' @keywords internal
hidden_record <- function(shown, args) {
  crowd_ids <- unique(args$crowd)
  crowd_names <- vapply(
    crowd_ids,
    function(crwd) {
      translated <- args$translations[[paste0("crowd_", crwd)]]
      if (rlang::is_string(translated)) translated else crwd
    },
    character(1)
  )
  labels <- get_raw_labels(data = args$data, col_pos = args$dep)
  labels[is.na(labels)] <- args$dep[is.na(labels)]
  labels <- as.character(keep_subitem(
    fct = labels,
    label_separator = args$label_separator
  ))
  list(
    crowd = rlang::set_names(unname(crowd_names), crowd_ids),
    dep = args$dep,
    label = rlang::set_names(labels, args$dep),
    hidden = rlang::set_names(
      lapply(crowd_ids, function(crwd) setdiff(args$dep, shown[[crwd]])),
      crowd_ids
    ),
    note = args$translations$hidden_note,
    note_some_prefix = args$translations$hidden_note_some_prefix,
    note_some_suffix = args$translations$hidden_note_some_suffix
  )
}

#' Attach the Record of Hidden Variables
#'
#' @param x A result of [makeme()].
#' @param record A record from [hidden_record()], or `NULL` to leave `x` as
#'   it is.
#'
#' @return `x`, with the record as its `saros_hidden` attribute.
#'
#' @keywords internal
add_hidden_record <- function(x, record) {
  if (!is.null(record)) {
    attr(x, "saros_hidden") <- record
  }
  x
}

#' Merge Translations
#'
#' Internal helper function that fills in the entries of `translations` the
#' caller did not name. The layers are, from the bottom: the package default,
#' the global setting, the list given in the call. Each is merged the way
#' [global_settings_set()] merges, so a list in the call behaves like the same
#' list set globally.
#'
#' @param translations The resolved `translations` argument: the list given in
#'   the call if there was one, otherwise the global setting or the default.
#' @param global The `translations` of the global settings, or `NULL`.
#' @param default The default `translations` of [makeme()].
#'
#' @return `default` with the entries of `global` and then of `translations`
#'   laid over it:
#'   - Entries without a name cannot be looked up, and are left out
#'   - A `NULL` entry is kept, so that the validation reports it
#'   - A `translations` that is not a bare list is returned unchanged, also
#'     for the validation to report
#'
#' @keywords internal
merge_translations <- function(translations, global = NULL, default = list()) {
  if (!rlang::is_bare_list(translations)) {
    return(translations)
  }
  out <- default
  for (layer in list(global, translations)) {
    if (rlang::is_bare_list(layer)) {
      out <- utils::modifyList(out, layer, keep.null = TRUE)
    }
  }
  out
}

#' Thresholds of the Hide Rules for Each Variable
#'
#' Internal helper. A `hide_for_crowd_if_*` threshold can be a whole number,
#' or whole numbers named by variable with at most one unnamed value for the
#' others (#662). A name that is not a column of `data` is an error, so that
#' a typing error does not switch a rule off; a column that is not among
#' `dep` is ignored, so that one setting with [global_settings_set()] can
#' serve every call of a report. Without an unnamed value, the variables not
#' named get the default of [makeme()].
#'
#' @param args List of makeme function arguments
#' @param data Data frame being analyzed
#' @param call The call to name in an error
#'
#' @return `args`, with an unnamed value in every named threshold
#'
#' @keywords internal
resolve_thresholds <- function(args, data, call = rlang::caller_env()) {
  for (arg in threshold_args()) {
    x <- args[[arg]]
    nms <- names(x)
    if (is.null(nms)) {
      next
    }
    named <- nms[!is.na(nms) & nms != ""]
    unknown <- setdiff(named, colnames(data))
    if (length(unknown) > 0) {
      cli::cli_abort(
        c(
          "{.arg {arg}} names {cli::qty(unknown)} {?a variable/variables} that {?is/are} not in {.arg data}: {.var {unknown}}.",
          "i" = "A threshold is named by the column name of its variable.",
          "i" = "If it is not in the call, it was set with {.fn global_settings_set}."
        ),
        call = call
      )
    }
    if (length(named) == length(x)) {
      args[[arg]] <- c(x, eval(formals(makeme)[[arg]]))
    }
  }
  args
}

# Whether the output has a group for the respondents without a value of
# `indep`: always in the box plots, never in their table, and as `showNA` says
# in the others (#776)
shows_missing_indep <- function(args) {
  type <- as.character(args[["type"]])[1]
  if (type %in% c("int_plot_html", "int_plot_docx")) {
    return(TRUE)
  }
  !type %in% "int_table_html" && !identical(args[["showNA"]][1], "never")
}

threshold_args <- function() {
  c(
    "hide_for_crowd_if_valid_n_below",
    "hide_for_crowd_if_category_k_below",
    "hide_for_crowd_if_category_n_below",
    "hide_for_crowd_if_cell_n_below",
    "hide_for_crowd_if_indep_n_below",
    "hide_for_crowd_if_other_answers_n_below",
    "hide_for_crowd_if_valid_prop_below",
    "hide_for_crowd_if_units_below",
    "hide_for_crowd_if_unit_coverage_below"
  )
}
