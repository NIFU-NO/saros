add_label_tooltip <- function(
  desc_tbl,
  digits = 2,
  label_glue_exp = "Median: %.*f",
  tooltip_glue_exp = "M = %.*f, SD = %.*f\nMedian = %.*f, MAD = %.*f\nIQR = %.*f\nN = %d (valid), %d (miss)\nMin = %.*f, Max = %.*f",
  label_mean_glue_exp = "Mean: %.*f",
  show_extremes = FALSE,
  median_min_n = 20,
  label_statistic = "median"
) {
  stats <- as.data.frame(desc_tbl)[c(
    "mean",
    "sd",
    "median",
    "mad",
    "iqr",
    "n_valid",
    "n_miss",
    "min",
    "max"
  )]
  stats$n_valid <- as.integer(stats$n_valid)
  stats$n_miss <- as.integer(stats$n_miss)
  stats[-(6:7)] <- lapply(stats[-(6:7)], as.numeric)
  small <- stats$n_valid < median_min_n
  hidden <- matrix(
    FALSE,
    nrow = nrow(stats),
    ncol = ncol(stats),
    dimnames = list(NULL, names(stats))
  )
  hidden[, c("median", "mad", "iqr")] <- small
  hidden[, c("min", "max")] <- !show_extremes

  # A small group is a label with its mean, at the mean (#778)
  label_mean <- small | identical(label_statistic, "mean")
  desc_tbl |>
    dplyr::mutate(
      .tooltip = fill_stat_template(tooltip_glue_exp, stats, hidden, digits),
      .label = dplyr::if_else(
        label_mean,
        sprintf(label_mean_glue_exp, digits, .data$mean),
        sprintf(label_glue_exp, digits, .data$median)
      ),
      .label_y = dplyr::if_else(
        label_mean,
        as.numeric(.data$mean),
        as.numeric(.data$median)
      )
    )
}

#' Apply label wrapping based on plot layout
#'
#' Helper function to consistently wrap variable labels based on whether
#' they appear on facet strips or x-axis, and whether inverse layout is used.
#'
#' @param data Data frame containing .variable_label column
#' @param indep_length Number of independent variables (0 or 1)
#' @param inverse Logical, whether inverse layout is used
#' @param strip_width Width for facet strip labels
#' @param x_axis_label_width Width for x-axis labels
#' @return Data frame with wrapped .variable_label column
#' @keywords internal
apply_label_wrapping <- function(
  data,
  indep_length,
  inverse,
  strip_width,
  x_axis_label_width
) {
  if (indep_length == 0) {
    # When no independent variable, variable labels are on x-axis
    data[[".variable_label"]] <-
      strip_wrap_var(data[[".variable_label"]], width = x_axis_label_width)
  } else if (indep_length == 1 && isFALSE(inverse)) {
    # When faceting by variable labels, apply strip_width wrapping
    data[[".variable_label"]] <-
      strip_wrap_var(data[[".variable_label"]], width = strip_width)
  } else if (indep_length == 1 && isTRUE(inverse)) {
    # When variable labels are on x-axis, apply x_axis_label_width wrapping
    data[[".variable_label"]] <-
      strip_wrap_var(data[[".variable_label"]], width = x_axis_label_width)
  }
  data
}

#' @export
make_content.int_plot_html <-
  function(type, ..., min_value = -Inf, max_value = Inf) {
    dots <- rlang::list2(...)

    # No answers to draw: an empty data frame, as makeme() returns for an
    # empty result and the Word types since #736. The box plots are drawn
    # from `data`, and without rows this stopped with "argument `width`
    # should be a non-empty vector" (#770).
    if (is.null(dots[["data"]]) || nrow(dots[["data"]]) == 0) {
      return(data.frame())
    }

    # The plot data holds the answer of each respondent, with their group of
    # `indep`, so a download of the figure's data gets the statistics of
    # `int_table_html` for the same call instead (#715). Made before `dots`
    # is changed below. If they cannot be made, `make_link()` stops rather
    # than write the answers. Their warnings, such as for variables without
    # labels, are not the plot's.
    download <- tryCatch(
      suppressWarnings(make_content.int_table_html(...)),
      error = function(e) NULL
    )

    limits <- interval_limits(dots)

    dep_labels <- get_raw_labels(dots$data, col_pos = dots$dep)
    dep_axis_text_var <- get_dep_display_column(length(dots$dep), dep_labels)
    dep_labels <- data.frame(
      .variable_name = names(dep_labels),
      .variable_label = unname(dep_labels)
    )
    # Always apply keep_subitem to ensure consistency with simple_descriptives()
    dep_labels[[".variable_label"]] <-
      keep_subitem(
        dep_labels[[".variable_label"]],
        label_separator = dots$label_separator,
        ordered = FALSE
      )

    hide_axis_text <-
      isTRUE(dots$hide_axis_text_if_single_variable) &&
      length(dots$indep) == 0 &&
      length(dots$dep) == 1

    if (isTRUE(hide_axis_text)) {
      dep_labels[[".variable_label_original"]] <- dep_labels[[
        ".variable_label"
      ]]
      dep_labels[[".variable_label"]] <- ""
    }

    # `sort_indep_by` reaches the plot by reordering the levels the axis or
    # facet is drawn from, taking the order from the same summary column the
    # table types read (#608). strip_wrap_var() only renames levels, so the
    # order set here survives the wrapping below.
    if (length(dots$indep) == 1) {
      indep_levels <- get_indep_level_order(
        data_summary = dots$data_summary,
        data = dots$data,
        indep = dots$indep
      )
      if (length(indep_levels) > 0) {
        dots$data[[dots$indep]] <- relevel_preserving_attributes(
          dots$data[[dots$indep]],
          levels = indep_levels
        )
      }
    }

    x_axis_var <- dep_axis_text_var
    facet_var <- character()
    if (length(dots$indep) == 1 && isFALSE(dots$inverse)) {
      x_axis_var <- dots$indep
      dots$data[[dots$indep]] <-
        strip_wrap_var(dots$data[[dots$indep]], width = dots$x_axis_label_width)
      facet_var <- dep_axis_text_var
    }
    if (length(dots$indep) == 1 && isTRUE(dots$inverse)) {
      x_axis_var <- dep_axis_text_var
      facet_var <- dots$indep
    }

    # Apply label wrapping to dep_labels
    dep_labels <- apply_label_wrapping(
      dep_labels,
      indep_length = length(dots$indep),
      inverse = dots$inverse,
      strip_width = dots$strip_width,
      x_axis_label_width = dots$x_axis_label_width
    )

    desc_tbl <- simple_descriptives(
      data = dots$data,
      y_var = dots$dep,
      x_var = dots$indep,
      na.rm = TRUE,
      label_separator = dots$label_separator
    ) |>
      add_label_tooltip(
        label_glue_exp = dots$translations$int_plot_label,
        tooltip_glue_exp = dots$translations$int_plot_tooltip,
        label_mean_glue_exp = dots$translations[["int_plot_label_mean"]] %||%
          "Mean: %.*f",
        show_extremes = limits$show_extremes,
        median_min_n = limits$median_min_n,
        label_statistic = limits$label
      )

    # Apply same label wrapping to desc_tbl
    desc_tbl <- apply_label_wrapping(
      desc_tbl,
      indep_length = length(dots$indep),
      inverse = dots$inverse,
      strip_width = dots$strip_width,
      x_axis_label_width = dots$x_axis_label_width
    )

    if (isTRUE(hide_axis_text) && ".variable_label" %in% colnames(desc_tbl)) {
      desc_tbl[[".variable_label"]] <- ""
    }

    p_data <-
      dots$data |>
      tidyr::pivot_longer(
        cols = tidyselect::all_of(dots$dep),
        names_to = ".variable_name",
        values_to = ".value"
      ) |>
      dplyr::left_join(y = dep_labels, by = ".variable_name") |>
      dplyr::select(
        tidyselect::all_of(c(
          ".variable_name",
          ".variable_label",
          ".value",
          dots$indep # Include indep variable(s) if present
        )),
        tidyselect::any_of(".variable_label_original")
      )
    attr(p_data, "saros_row_level") <- TRUE
    attr(p_data, "saros_download") <- download

    # The box is drawn from the median and the quartiles, so groups with too
    # few answers get none, and no violin (#778)
    group <- vctrs::vec_group_id(p_data[c(".variable_name", dots$indep)])
    n_valid <- tabulate(group[!is.na(p_data$.value)], nbins = max(group))
    drawn <- p_data[n_valid[group] >= limits$median_min_n, ]
    all_drawn <- nrow(drawn) == nrow(p_data)

    out <-
      p_data |>
      ggplot2::ggplot(
        mapping = ggplot2::aes(
          y = .data[[".value"]],
          x = .data[[x_axis_var]],
          fill = .data[[x_axis_var]]
        )
      )
    if (!all_drawn) {
      # Every group in every panel, before the others are left out, keeps
      # their order and colours. Without `y`, as the axis would otherwise
      # show the smallest and the largest answer.
      out <- out +
        ggplot2::geom_blank(
          data = dplyr::distinct(
            p_data,
            dplyr::pick(tidyselect::all_of(c(x_axis_var, facet_var)))
          ),
          mapping = ggplot2::aes(
            x = .data[[x_axis_var]],
            fill = .data[[x_axis_var]]
          ),
          inherit.aes = FALSE
        )
    }
    if (nrow(drawn) == 0) {
      # Only labels: an axis from a standard deviation below the means to one
      # above has room for them
      spread <- dplyr::coalesce(as.numeric(desc_tbl[["sd"]]), 0)
      out <- out +
        ggplot2::geom_blank(
          data = dplyr::bind_rows(
            dplyr::mutate(desc_tbl, .value = .data[["mean"]] - spread),
            dplyr::mutate(desc_tbl, .value = .data[["mean"]] + spread)
          ),
          mapping = ggplot2::aes(
            x = .data[[x_axis_var]],
            y = .data[[".value"]]
          ),
          inherit.aes = FALSE,
          na.rm = TRUE
        )
    } else {
      out <- out +
        ggiraph::geom_violin_interactive(
          data = if (!all_drawn) drawn,
          scale = "count",
          # The default of ggplot2, which warns of a panel without violins
          width = .9,
          na.rm = TRUE
        ) +
        ggiraph::geom_boxplot_interactive(
          data = if (!all_drawn) drawn,
          staplewidth = .1,
          width = .1,
          fill = "white",
          outlier.shape = if (limits$show_extremes) 19 else NA,
          na.rm = TRUE
        )
    }
    out <- out +
      ggiraph::geom_label_interactive(
        data = desc_tbl,
        mapping = ggplot2::aes(
          x = .data[[x_axis_var]],
          y = .data[[".label_y"]],
          label = .data[[".label"]],
          tooltip = .data[[".tooltip"]]
        ),
        vjust = 1.5,
        fill = "white",
        inherit.aes = FALSE,
        na.rm = TRUE
      )

    out <- out +
      ggplot2::guides(fill = "none") +
      ggplot2::theme(legend.position = "none")

    # Without a title, an axis would be titled by the name of its internal
    # column
    if (startsWith(x_axis_var, ".variable_")) {
      out <- out + ggplot2::labs(x = NULL)
    }
    if (is.null(attr(p_data[[".value"]], "label", exact = TRUE))) {
      out <- out + ggplot2::labs(y = NULL)
    }

    if (length(facet_var) > 0) {
      out <- out +
        ggplot2::facet_grid(
          rows = ggplot2::vars(!!rlang::sym(facet_var)),
          scales = "free",
          switch = "both"
        )
    }
    out <- attach_dep_label_prefix(out, dots$main_question)
    # With an independent variable the label is always drawn, in the facet
    # strip, so only blanking hides it.
    out <- attach_dep_label_hidden(out, hide_axis_text)
    if (isFALSE(dots$vertical)) {
      out <- out + ggplot2::coord_flip()
    }

    out
  }
