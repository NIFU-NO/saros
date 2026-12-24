# Stops on the first argument of makeme() that fails its rule. Checks only:
# `params` is returned as it came, invisibly.
#
# Until #641 a failed rule raised a warning that promised the default, and the
# function returned `params` with the default filled in. Its only caller threw
# the return value away, so the invalid value was used all the same.
validate_makeme_options <- function(params, call = rlang::caller_env()) {
  unwanted_args <- names(params)[!names(params) %in% c(names(formals(makeme)))]
  if (length(unwanted_args) > 0) {
    cli::cli_abort(
      "{.arg {unwanted_args}} are not recognized valid arguments.",
      call = call
    )
  }

  # Safely evaluate defaults for makeme() formals.
  # Some formals (e.g. data, dep, indep, ...) have no default value; attempting
  # to eval() those symbols causes an error. We treat missing/unevaluable
  # defaults as NULL which is then overridden by supplied params or validated
  # downstream.
  fm <- formals(makeme)[!names(formals(makeme)) %in% .saros.env$ignore_args]
  env <- lapply(
    fm,
    function(x) {
      tryCatch(
        eval(x, envir = parent.frame()),
        error = function(.) NULL
      )
    }
  )
  # A rule is `fun`, a predicate, and `expected`, the words that complete
  # "<argument> must be ...". The rule builders in checks.R carry their own
  # `expected`, as an attribute of the predicate. An `expected` that needs
  # cli::format_inline() is a function, called only when the rule fails:
  # formatting all of them took a third or more of a makeme() call on small
  # data (#708).
  check_param <- function(param_name, rule) {
    value <- params[[param_name]]
    # isTRUE(): a predicate that compares an NA gives NA, which is not a pass
    if (isTRUE(rule$fun(value))) {
      return(invisible())
    }
    abort_invalid_arg(
      arg = param_name,
      value = value,
      expected = expected_text(rule$expected %||% attr(rule$fun, "expected")),
      global = TRUE,
      call = call
    )
  }
  expected_text <- function(expected) {
    if (is.function(expected)) expected() else expected
  }
  one_of <- function(values) {
    force(values)
    function() cli::format_inline("one of {.or {.val {values}}}")
  }
  crowds <- c("target", "others", "parent", "all")
  some_crowds <- function() {
    cli::format_inline("one or more of {.and {.val {crowds}}}")
  }
  colours <- "`NULL`, a function, or a character vector of colours"

  arg_params <-
    list(
      # Data frames
      data = list(
        fun = function(x) {
          inherits(x, "data.frame") || is_survey_data(x)
        },
        expected = "a data frame or a survey object"
      ),

      # Character vectors (not enums)
      type = list(fun = validate_string_rule()),

      # String parameters (possibly NULL)
      mesos_var = list(fun = validate_string_rule(null_allowed = TRUE)),
      mesos_group = list(fun = validate_string_rule(null_allowed = TRUE)),
      # Keyed on a misspelling, `hide_for_all_if_hidden_for_crowd`, until
      # #627, so the argument was never checked and a typo silently turned
      # the rule off.
      hide_against_subtraction = list(
        fun = function(x) {
          rlang::is_string(x) && x %in% c("no", "next_group", "comparison")
        },
        expected = one_of(c("no", "next_group", "comparison"))
      ),
      hide_for_all_crowds_if_hidden_for_crowd = list(
        fun = function(x) {
          is.null(x) ||
            (is.character(x) &&
              length(x) > 0 &&
              all(x %in% crowds))
        },
        expected = function() paste0("`NULL`, or ", some_crowds())
      ),
      docx_path = list(fun = validate_string_rule(null_allowed = TRUE)),
      mesos_parent_var = list(fun = validate_string_rule(null_allowed = TRUE)),
      hide_log = list(fun = validate_string_rule(null_allowed = TRUE)),
      label_separator = list(fun = validate_character_vector_rule(null_allowed = TRUE)),
      labels_always_at_top = list(fun = validate_character_vector_rule(null_allowed = TRUE)),
      labels_always_at_bottom = list(fun = validate_character_vector_rule(null_allowed = TRUE)),
      categories_treated_as_na = list(fun = validate_character_vector_rule(null_allowed = TRUE)),
      font_family = list(fun = validate_string_rule()),
      data_label_decimal_symbol = list(fun = validate_string_rule()),

      # Boolean
      require_common_categories = list(fun = validate_bool_rule()),
      simplify_output = list(fun = validate_bool_rule()),
      record_hidden = list(fun = validate_bool_rule()),
      parent_includes_target = list(fun = validate_bool_rule()),
      descend = list(fun = validate_bool_rule(null_allowed = TRUE)),
      vertical = list(fun = validate_bool_rule()),
      hide_for_crowd_if_all_na = list(fun = validate_bool_rule()),
      hide_axis_text_if_single_variable = list(fun = validate_bool_rule()),
      totals = list(fun = validate_bool_rule()),
      table_main_question_as_header = list(fun = validate_bool_rule()),
      table_wide = list(fun = validate_bool_rule()),
      add_n_to_label = list(fun = validate_bool_rule()),
      add_n_to_category = list(fun = validate_bool_rule()),
      # Without a rule until #651: a value of the wrong kind, such as "yes",
      # was taken as FALSE or passed on until something else failed.
      add_n_to_dep_label = list(fun = validate_bool_rule()),
      add_n_to_indep_label = list(fun = validate_bool_rule()),
      descend_indep = list(fun = validate_bool_rule()),
      hide_indep_cat_for_all_crowds_if_hidden_for_crowd = list(fun = validate_bool_rule()),
      error_on_duplicates = list(fun = validate_bool_rule()),
      html_interactive = list(fun = validate_bool_rule()),
      inverse = list(fun = validate_bool_rule()),

      # Numeric and integer with ranges
      hide_label_if_prop_below = list(fun = validate_double_rule(min = 0, max = 1)),
      n_categories_limit = list(fun = validate_integerish_rule(min = 0)),
      digits = list(fun = validate_integerish_rule(min = 0, null_allowed = TRUE)),
      label_font_size = list(fun = validate_integerish_rule(min = 0, max = 72)),
      main_font_size = list(fun = validate_integerish_rule(min = 0, max = 72)),
      strip_font_size = list(fun = validate_integerish_rule(min = 0, max = 72)),
      legend_font_size = list(fun = validate_integerish_rule(min = 0, max = 72)),
      strip_width = list(fun = validate_integerish_rule(min = 0, max = 200)),
      x_axis_label_width = list(fun = validate_integerish_rule(min = 0, max = 200)),
      plot_height = list(fun = validate_double_rule(min = 0, max = 200, null_allowed = TRUE)),
      # A number, or numbers named by variable (#662)
      hide_for_crowd_if_valid_n_below = list(fun = validate_threshold_rule()),
      hide_for_crowd_if_category_k_below = list(fun = validate_threshold_rule()),
      hide_for_crowd_if_category_n_below = list(fun = validate_threshold_rule()),
      hide_for_crowd_if_cell_n_below = list(fun = validate_threshold_rule()),
      # The rules on the groups of indep (#776, #777)
      hide_for_crowd_if_indep_n_below = list(fun = validate_threshold_rule()),
      hide_for_crowd_if_other_answers_n_below = list(fun = validate_threshold_rule()),
      # A share, or shares named by variable (#663)
      hide_for_crowd_if_valid_prop_below = list(fun = validate_threshold_rule(share = TRUE)),
      hide_prop_numerator = list(
        fun = function(x) rlang::is_string(x) && x %in% c("valid", "all"),
        expected = one_of(c("valid", "all"))
      ),
      # The coverage rules (#664)
      hide_for_crowd_if_units_below = list(fun = validate_threshold_rule()),
      hide_for_crowd_if_unit_coverage_below = list(fun = validate_threshold_rule(share = TRUE)),
      hide_coverage_unit_var = list(fun = validate_string_rule(null_allowed = TRUE)),
      hide_coverage_units = list(
        fun = is_coverage_units,
        expected = paste0(
          "`NULL`, or a data frame with a column of groups and a numeric ",
          "column `units` without `NA` or negative values"
        )
      ),
      show_extremes = list(fun = validate_bool_rule()),
      hide_median_if_n_below = list(fun = validate_integerish_rule(min = 0)),
      interval_label = list(
        fun = function(x) {
          is.character(x) && length(x) >= 1 && x[1] %in% c("median", "mean")
        },
        expected = one_of(c("median", "mean"))
      ),
      hide_coverage_unit_min_n = list(fun = validate_integerish_rule(min = 1)),
      hide_prop_denominator = list(
        fun = is_prop_denominator,
        expected = paste0(
          "\"asked\", \"respondents\", or a data frame with a column of ",
          "groups and a numeric column `size` without `NA` or negative values"
        )
      ),

      # Enums
      table_columns = list(
        fun = function(x) {
          is.null(x) ||
            (is.character(x) &&
              length(x) > 0 &&
              all(x %in% int_table_column_keys()) &&
              !anyDuplicated(x))
        },
        expected = function() {
          paste0(
            "`NULL`, or some of ",
            cli::format_inline("{.val {int_table_column_keys()}}"),
            ", each once"
          )
        }
      ),
      crowd = list(
        fun = function(x) {
          is.character(x) && all(x %in% crowds)
        },
        expected = some_crowds
      ),
      # The first and last questions, and the difference from a crowd (#661)
      sort_dep_reference = list(
        fun = function(x) is.null(x) || (rlang::is_string(x) && x %in% crowds),
        expected = function() paste0("`NULL` or ", one_of(crowds)())
      ),
      # The first of the choices, as for the other choices
      sort_dep_difference = list(
        fun = function(x) {
          is.character(x) && length(x) >= 1 && x[1] %in% c("signed", "absolute")
        },
        expected = one_of(c("signed", "absolute"))
      ),
      dep_first_n = list(fun = validate_integerish_rule(min = 1, null_allowed = TRUE)),
      dep_last_n = list(fun = validate_integerish_rule(min = 1, null_allowed = TRUE)),
      # Theme scores (#660)
      themes = list(
        fun = is_themes,
        expected = paste0(
          "`NULL`, or a data frame with the columns `theme` and `variable`, ",
          "without `NA`"
        )
      ),
      theme_score = list(
        fun = function(x) {
          is.character(x) && length(x) >= 1 && x[1] %in% c("mean", "share")
        },
        expected = one_of(c("mean", "share"))
      ),
      theme_positive = list(
        fun = is_theme_positive,
        expected = paste0(
          "`NULL`, a character vector of categories, or a data frame with ",
          "the columns `theme` and `category`, without `NA`"
        )
      ),
      theme_min_answered = list(fun = validate_double_rule(min = 0, max = 1)),
      # Columns beside the bars (#657)
      side_columns = list(
        fun = function(x) {
          is.null(x) ||
            (is.character(x) &&
              length(x) > 0 &&
              all(x %in% side_column_keys()) &&
              !anyDuplicated(x))
        },
        expected = function() {
          paste0(
            "`NULL`, or some of ",
            cli::format_inline("{.val {side_column_keys()}}"),
            ", each once"
          )
        }
      ),
      # Two survey cycles (#659). prepare_cycles() checks them against the
      # data.
      cycle_var = list(fun = validate_string_rule(null_allowed = TRUE)),
      cycle_current = list(
        fun = function(x) {
          is.null(x) || (is.atomic(x) && length(x) == 1 && !is.na(x))
        },
        expected = "`NULL` or a single value"
      ),
      cycle_previous = list(
        fun = function(x) {
          is.null(x) || (is.atomic(x) && length(x) == 1 && !is.na(x))
        },
        expected = "`NULL` or a single value"
      ),
      cycle_comparable = list(
        fun = validate_character_vector_rule(null_allowed = TRUE)
      ),
      cycle_display = list(
        fun = function(x) {
          is.character(x) && length(x) >= 1 && x[1] %in% c("bars", "panel")
        },
        expected = one_of(c("bars", "panel"))
      ),
      data_label = list(
        fun = function(x) {
          is.character(x) && any(env$data_label == x[1])
        },
        expected = one_of(env$data_label)
      ),
      data_label_position = list(
        fun = function(x) {
          is.character(x) && any(env$data_label_position == x[1])
        },
        expected = one_of(env$data_label_position)
      ),
      showNA = list(
        fun = function(x) {
          is.character(x) && any(env$showNA == x[1])
        },
        expected = one_of(env$showNA)
      ),
      colour_palette = list(
        fun = function(x) {
          (is.character(x) && all(is_colour(x))) ||
            is.null(x) ||
            is.function(x)
        },
        expected = colours
      ),
      colour_na = list(
        fun = function(x) {
          (is.character(x) && all(is_colour(x))) ||
            is.null(x) ||
            is.function(x)
        },
        expected = colours
      ),
      colour_2nd_binary_cat = list(
        fun = function(x) {
          is.null(x) || (rlang::is_string(x) && isTRUE(is_colour(x)))
        },
        expected = "`NULL` or a single colour"
      ),

      # Objects
      # The file is not looked for here: a template set globally with a
      # relative path need not resolve from the folder of every chunk, and
      # only Word output reads it.
      docx_template = list(
        fun = function(x) {
          is.null(x) || rlang::is_string(x) || inherits(x, "rdocx")
        },
        expected = "`NULL`, the path to a Word file, or an rdocx object"
      ),

      # List
      hide_log_columns = list(
        fun = is_hide_log_columns,
        expected = paste0(
          "`NULL`, or a list of single values named by column, with names ",
          "that are not among the columns of the log"
        )
      ),
      translations = list(
        fun = function(x) {
          rlang::is_bare_list(x) &&
            all(vapply(x, is.character, logical(1)))
        },
        expected = "a list in which every entry is a character string"
      ) ### SHOULD BE MORE SPECIFIC FOR EACH ITEM?
    )

  for (par in names(arg_params)) {
    check_param(par, arg_params[[par]])
  }

  if (
    any(c("target", "others", "parent") %in% params$crowd) &&
      !(rlang::is_string(params$mesos_var) &&
        rlang::is_string(params$mesos_group))
  ) {
    cli::cli_abort(
      "{.arg mesos_var} and {.arg mesos_group} must be specified (as strings) when {.arg crowd} contains {.val 'target'}, {.val 'others'} or {.val 'parent'}.",
      call = call
    )
  }
  # The reference crowd of the sort (#661) and the crowds of the side
  # columns (#657) need what a crowd needs
  other_crowds <- c(
    params$sort_dep_reference,
    side_column_crowds(params$side_columns)
  )
  needs_mesos <- intersect(c("target", "others", "parent"), other_crowds)
  if (
    length(needs_mesos) > 0 &&
      !(rlang::is_string(params$mesos_var) &&
        rlang::is_string(params$mesos_group))
  ) {
    cli::cli_abort(
      "{.arg mesos_var} and {.arg mesos_group} must be specified (as strings) when {.arg sort_dep_reference} or {.arg side_columns} name{?s} the crowd{?s} {.val {needs_mesos}}.",
      call = call
    )
  }

  # The parent crowd needs the column of the parents (#658)
  if ("parent" %in% c(params$crowd, other_crowds)) {
    if (!rlang::is_string(params$mesos_parent_var)) {
      cli::cli_abort(
        "{.arg mesos_parent_var} must name the column of the parent units when {.arg crowd}, {.arg sort_dep_reference} or {.arg side_columns} contains {.val parent}.",
        call = call
      )
    }
    if (!params$mesos_parent_var %in% colnames(params$data)) {
      cli::cli_abort(
        "{.arg mesos_parent_var}: {.var {params$mesos_parent_var}} not found in data.",
        call = call
      )
    }
  }

  if (rlang::is_string(params$mesos_var)) {
    if (!any(colnames(params$data) == params$mesos_var)) {
      cli::cli_abort(
        "{.arg mesos_var}: {.arg {params$mesos_var}} not found in data.",
        call = call
      )
    }
    if (all(is.na(params$data[[params$mesos_var]]))) {
      cli::cli_abort(
        "{.arg mesos_var}: All mesos_var entries are NA.",
        call = call
      )
    }
    if (
      !rlang::is_string(params$mesos_group) ||
        !params$mesos_group %in%
          as.character(unique(params$data[[params$mesos_var]]))
    ) {
      cli::cli_abort(
        "{.arg mesos_group} ({.val {params$mesos_group}}) must be a value found in {params$mesos_var}.",
        call = call
      )
    }
  }

  invisible(params)
}
