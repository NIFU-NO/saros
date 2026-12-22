simple_descriptives_int_table <- function(
  data,
  y_var,
  x_var = NULL,
  na.rm = TRUE
) {
  dplyr::summarize(
    data,
    dplyr::across(
      tidyselect::all_of(y_var),
      list(
        mean = ~ mean(.x, na.rm = na.rm),
        sd = ~ sd(.x, na.rm = na.rm),
        median = ~ stats::median(.x, na.rm = na.rm),
        mad = ~ stats::mad(.x, na.rm = na.rm),
        iqr = ~ stats::IQR(.x, na.rm = na.rm),
        n_valid = ~ sum(!is.na(.x)),
        n_miss = ~ sum(is.na(.x)),
        n = ~ dplyr::n(),
        # NA for a group without values, not Inf with a warning (#734)
        min = ~ if (all(is.na(.x))) NA_real_ else min(.x, na.rm = na.rm),
        max = ~ if (all(is.na(.x))) NA_real_ else max(.x, na.rm = na.rm)
      ),
      .names = "{.fn}"
    ),
    .by = tidyselect::all_of(x_var)
  )
}
simplest_descriptives_table <- function(data, y_var, x_var = NULL) {
  dplyr::summarize(
    data,
    dplyr::across(
      tidyselect::all_of(y_var),
      list(
        n_valid = ~ sum(!is.na(as.character(.x)), na.rm = TRUE),
        n = ~ dplyr::n()
      ),
      .names = "{.fn}"
    ),
    .by = tidyselect::all_of(x_var)
  )
}

simple_descriptives <- function(
  data,
  y_var,
  x_var = NULL,
  na.rm = TRUE,
  table_wide = FALSE,
  n_categories_limit = Inf,
  x_levels = NULL,
  label_separator = NULL,
  drop_na_group = na.rm
) {
  # `na.rm` is for the statistics, `drop_na_group` for the rows without a
  # group. sigtest_table_html keeps those rows when NA is shown, but its
  # statistics still skip missing answers (#734).
  if (length(x_var) > 1) {
    cli::cli_abort("{.arg x_var} must be of length 1 or {.code NULL}.")
  }

  out <-
    y_var |>
    rlang::set_names() |>
    lapply(function(yvar) {
      is_integerish <- is.numeric(data[[yvar]]) || is.ordered(data[[yvar]])
      yvar_label <- get_raw_labels(data, col_pos = yvar)
      yvar_label_prefix <- get_main_question(
        yvar_label,
        label_separator = label_separator
      )
      yvar_label <-
        keep_subitem(
          yvar_label,
          label_separator = label_separator,
          ordered = FALSE
        )
      yvar_variable_position <- which(names(data) == yvar)
      if (is.ordered(data[[yvar]])) {
        data[[yvar]] <- as.numeric(data[[yvar]])
      }
      # Grouping a variable by itself is degenerate; summarize it ungrouped.
      # Kept iteration-local rather than reassigning `x_var`, so that it is
      # plain this only concerns the y_var at hand.
      group_var <- if (rlang::is_string(x_var) && yvar != x_var) x_var

      # Must stay below get_raw_labels() above: `[.data.frame` drops the plain
      # `label` attribute that labelled::var_label() sets on a bare vector.
      if (
        isTRUE(drop_na_group) &&
          rlang::is_string(group_var) &&
          group_var %in% names(data)
      ) {
        data <- data[!is.na(data[[group_var]]), , drop = FALSE]
      }

      if (is_integerish) {
        out <- simple_descriptives_int_table(
          data,
          y_var = yvar,
          x_var = group_var,
          na.rm = na.rm
        )
      } else {
        out <- simplest_descriptives_table(
          data,
          y_var = yvar,
          x_var = group_var
        )
      }
      # `.by` groups in order of appearance, so the summary has to be ordered
      # for it -- and the wide pivot built from it below -- to come out in the
      # intended category order. Done here, on one row per category, rather
      # than by sorting the rows of `data` first: the result is the same and
      # this stays cheap however large the dataset is.
      if (
        !is.null(x_levels) &&
          rlang::is_string(group_var) &&
          group_var %in% names(out)
      ) {
        out[[group_var]] <- relevel_preserving_attributes(
          out[[group_var]],
          levels = x_levels
        )
        out <- out[order(out[[group_var]]), , drop = FALSE]
      }

      out$.variable_position <- yvar_variable_position
      out$.variable_label <- yvar_label
      out$.variable_label_prefix <- yvar_label_prefix
      out
    }) |>
    dplyr::bind_rows(.id = ".variable_name")

  # Long format, either because it was asked for, because there is nothing to
  # pivot on, or because the wide table would have too many columns.
  if (
    !rlang::is_string(x_var) ||
      isFALSE(table_wide) ||
      !x_var %in% names(out) ||
      dplyr::n_distinct(out[[x_var]]) > n_categories_limit
  ) {
    return(out)
  }
  tidyr::pivot_wider(
    out,
    names_from = tidyselect::all_of(x_var),
    values_from = -tidyselect::all_of(x_var)
  )
}
