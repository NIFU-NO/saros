#' @export
make_content.cat_plot_html <-
  function(type, ...) {
    dots <- rlang::list2(...)

    data <- dots$data_summary

    # Nothing to draw: an empty data frame, as makeme() returns for an empty
    # result and the Word types since #736. It stopped with "missing value
    # where TRUE/FALSE needed" (#770).
    if (is.null(data) || nrow(data) == 0) {
      return(data.frame())
    }

    if (
      dots$showNA %in% c("never") && length(levels(data[[".category"]])) == 0
    ) {
      showna_arg_str <- "showNA = 'always'"

      cli::cli_warn(
        "Variables contain NA on all dep-by-indep cells. Returning an empty plot. Consider {.arg {showna_arg_str}} or check your data."
      )
      return(
        attach_dep_label_prefix(
          ggplot2::ggplot() + ggplot2::theme_void(),
          dots$main_question
        )
      )
      showna_arg_str
    }

    # The values of the columns beside the bars (#657) go into the data of
    # the figure, so that a download of it has them
    side_columns <- if (!is.null(dots$side_values)) dots$side_columns
    if (length(side_columns) > 0) {
      row <- match(
        side_key(data, get_indep_col_names(data)),
        dots$side_values$.side_key
      )
      for (col in setdiff(names(dots$side_values), ".side_key")) {
        data[[col]] <- dots$side_values[[col]][row]
      }
    }

    dep_var <- get_data_display_column(data)
    stat_col <- stringi::stri_c(
      ".",
      dots$data_label,
      ignore_null = TRUE
    )

    indep_vars <- get_indep_col_names(data)

    hide_axis_text <-
      isTRUE(dots$hide_axis_text_if_single_variable) &&
      length(indep_vars) == 0 &&
      dplyr::n_distinct(data[[dep_var]], na.rm = TRUE) == 1

    if (isTRUE(hide_axis_text)) {
      # Keep the label for later retrieval: txt_from_cat_mesos_plots() joins
      # crowds on it. When add_n_to_label() has already stored the label
      # without its "(N = ...)" suffix, keep that one instead, because the
      # suffix differs between crowds and would match nothing (#554, #624).
      if (!".variable_label_original" %in% colnames(data)) {
        data[[".variable_label_original"]] <- data[[dep_var]]
      }
      data[[dep_var]] <- ""
    }

    # With a single dependent variable and one independent variable on the
    # axis, the facet strip that would carry the label is left out below.
    dep_label_is_hidden <-
      isTRUE(hide_axis_text) ||
      (isTRUE(dots$hide_axis_text_if_single_variable) &&
        length(indep_vars) == 1 &&
        isFALSE(dots$inverse) &&
        dplyr::n_distinct(data$.variable_name) == 1)

    percentage <- dots$data_label %in% c("percentage", "percentage_bare")
    prop_family <- dots$data_label %in%
      c("percentage", "percentage_bare", "proportion")
    if (prop_family) {
      stat_col <- ".proportion"
    }
    side <- if (length(side_columns) > 0) {
      side_layout(
        side_columns,
        translations = dots$translations,
        prop_family = prop_family,
        max_value = suppressWarnings(max(data[[stat_col]], na.rm = TRUE))
      )
    }

    x_axis_var <- dep_var
    facet_var <- character()
    if (length(indep_vars) == 1 && isFALSE(dots$inverse)) {
      x_axis_var <- indep_vars
      facet_var <- dep_var
    }
    if (length(indep_vars) == 1 && isTRUE(dots$inverse)) {
      x_axis_var <- dep_var
      facet_var <- indep_vars
    }

    needs_reorder <- !is.ordered(data[[x_axis_var]]) && length(indep_vars) > 0
    # The bars are placed by `x_col`. Sorted within each facet, that is a key
    # of its own, the group pasted to its facet with "___", which
    # scale_x_reorder() strips for the axis. The column of the variable keeps
    # its groups: the data of the figure, which make_link() writes for
    # download, had the keys there (#742).
    x_col <- x_axis_var
    if (isTRUE(needs_reorder)) {
      x_col <- ".x_sort_key"
      # When the x-axis is the independent variable, leverage centralized
      # .indep_order (which already respects descend_indep and per-dep logic).
      if (
        identical(x_axis_var, indep_vars) && ".indep_order" %in% names(data)
      ) {
        data[[x_col]] <- reorder_within(
          x = data[[x_axis_var]],
          by = data[[".indep_order"]],
          within = data[, facet_var, drop = FALSE],
          fun = mean,
          na.rm = TRUE
        )
      } else {
        # Fallback: order by .sum_value within each facet (legacy behavior)
        data[[x_col]] <- reorder_within(
          x = data[[x_axis_var]],
          by = ifelse(is.na(data[[".sum_value"]]), 0, data[[".sum_value"]]),
          within = data[, facet_var, drop = FALSE],
          fun = mean,
          na.rm = TRUE
        )
      }
    }
    # The headings are in `translations` (#666)
    tr <- dots$translations
    tooltip_glue_specs <-
      c(
        "{(.category)}",
        paste0("{(", dep_var, ")}"),
        if (length(indep_vars)) {
          paste0("{(", indep_vars, ")}", collapse = ", ")
        },
        "{(.percentage)}",
        # The respondents: for survey data `.count` is weighted (#685)
        if (".count_respondents" %in% names(data)) {
          "{(.count_respondents)}"
        } else {
          "{(.count)}"
        },
        "{(.count_per_indep_group)}",
        "{(.count_per_dep)}"
      )
    names(tooltip_glue_specs) <- c(
      tr$tooltip_category,
      tr$tooltip_dependent,
      if (length(indep_vars)) tr$tooltip_independent,
      tr$tooltip_percentage,
      tr$tooltip_n_cell,
      tr$tooltip_n_indep_group,
      tr$tooltip_n_dep
    )
    # A heading must not hold a glue expression, nor a double quote that
    # would end the alert() of the text shown on click
    names(tooltip_glue_specs) <- escape_glue_text(names(tooltip_glue_specs))

    names(tooltip_glue_specs) <- paste0(names(tooltip_glue_specs), ":")

    tooltip_glue_specs <- stats::setNames(
      paste0("<b>", unname(tooltip_glue_specs), "</b>"),
      nm = names(tooltip_glue_specs)
    )
    tooltip_glue_specs <- paste0(
      names(tooltip_glue_specs),
      " ",
      unname(tooltip_glue_specs)
    )

    tooltip_glue_spec <- stringi::stri_c(
      tooltip_glue_specs,
      collapse = "\n",
      ignore_null = TRUE
    )
    ##
    onclick_glue_spec <- stats::setNames(
      paste0("<b>", unname(tooltip_glue_specs), "</b>"),
      nm = names(tooltip_glue_specs)
    )
    onclick_glue_spec <- paste0(
      names(onclick_glue_spec),
      " ",
      unname(onclick_glue_spec)
    )
    onclick_glue_spec <- c(
      onclick_glue_spec,
      paste0(
        escape_glue_text(tr$onclick_dep_name),
        ": {(.variable_name)}"
      ),
      paste0(
        escape_glue_text(tr$onclick_indep_name),
        ": ",
        escape_glue_text(paste0(indep_vars, collapse = ", "))
      )
    )
    onclick_glue_spec <- stringi::stri_replace_all_regex(
      onclick_glue_spec,
      pattern = "</*[bi]>|</*strong>|</*em>",
      replacement = ""
    )
    onclick_glue_spec <- stringi::stri_c(
      onclick_glue_spec,
      collapse = "\n",
      ignore_null = TRUE
    )

    p_data <-
      dplyr::mutate(
        data,
        .id = seq_len(nrow(data)),
        .percentage = round(.data$.proportion * 100, digits = dots$digits),
        .tooltip = glue::glue(tooltip_glue_spec),
        .onclick = glue::glue(onclick_glue_spec),
        .onclick = paste0('alert(\"', .data[[".onclick"]], '\");'),
        .onclick = stringi::stri_replace_all_regex(
          .data$.onclick,
          pattern = "\n",
          replacement = "\\\\n"
        )
      )
    p <-
      p_data |>
      ggplot2::ggplot(
        mapping = ggplot2::aes(
          y = .data[[stat_col]],
          x = .data[[x_col]],
          fill = .data$.category,
          group = .data$.category,
          label = .data$.data_label,
          # Group hover highlighting by category, so hovering any bar lights up
          # that category across every variable. This also matches the data_id
          # that scale_fill_discrete_interactive() gives the legend keys below,
          # which is what makes legend hover highlight the bars (#458).
          data_id = as.character(.data$.category),
          onclick = .data$.onclick
        )
      ) +
      ggiraph::geom_col_interactive(
        mapping = ggplot2::aes(tooltip = .data$.tooltip),
        position = if (prop_family) {
          ggplot2::position_stack(reverse = TRUE)
        } else {
          ggplot2::position_dodge(width = .9)
        },
        na.rm = TRUE,
        show.legend = TRUE
      ) +
      ggiraph::geom_text_interactive(
        mapping = ggplot2::aes(
          y = if (prop_family) {
            .data[[stat_col]]
          } else {
            if (dots$data_label_position == "center") {
              .data[[stat_col]] * 0.5 # Middle of bar
            } else if (dots$data_label_position == "bottom") {
              pmax(.data[[stat_col]] * 0.05, max(.data[[stat_col]]) * 0.01) # Near bottom
            } else if (dots$data_label_position == "top") {
              .data[[stat_col]] * 0.9 # Near top but inside
            } else if (dots$data_label_position == "above") {
              .data[[stat_col]] * 1.05 # Above bar
            } else {
              .data[[stat_col]] * 0.5 # Default to center
            }
          },
          colour = ggplot2::after_scale(
            x = hex_bw(.data$fill, na_colour = dots$colour_na)
          )
        ),
        position = if (prop_family) {
          if (dots$data_label_position == "center") {
            ggplot2::position_stack(vjust = 0.5, reverse = TRUE)
          } else if (dots$data_label_position == "bottom") {
            ggplot2::position_stack(vjust = 0.1, reverse = TRUE)
          } else if (dots$data_label_position == "top") {
            ggplot2::position_stack(vjust = 0.9, reverse = TRUE)
          } else if (dots$data_label_position == "above") {
            ggplot2::position_stack(vjust = 1.1, reverse = TRUE)
          } else {
            ggplot2::position_stack(vjust = 0.5, reverse = TRUE) # Default
          }
        } else {
          ggplot2::position_dodge(width = 0.9, reverse = FALSE)
        },
        hjust = if (prop_family) {
          0.5
        } else {
          if (dots$data_label_position == "center") {
            0.5
          } else if (dots$data_label_position == "bottom") {
            0.1
          } else if (dots$data_label_position == "top") {
            0.9
          } else if (dots$data_label_position == "above") {
            1.1
          } else {
            0.5
          }
        },
        na.rm = TRUE,
        show.legend = FALSE
      ) +
      ggplot2::scale_y_continuous(
        limits = c(
          -.003,
          if (!is.null(side)) side$upper else if (prop_family) 1.015 else NA
        ),
        # With side columns, the axis and its grid stay under the bars, and
        # the headings of the columns are on a second axis (#657)
        breaks = if (!is.null(side)) side$breaks else ggplot2::waiver(),
        minor_breaks = if (!is.null(side)) {
          side$minor_breaks
        } else {
          ggplot2::waiver()
        },
        expand = c(0, 0.03),
        labels = if (percentage) {
          function(x) stringi::stri_c(ignore_null = TRUE, x * 100, "%")
        } else {
          ggplot2::waiver()
        },
        sec.axis = if (!is.null(side)) {
          ggplot2::dup_axis(
            name = NULL,
            breaks = side$positions,
            labels = side$headings
          )
        } else {
          ggplot2::waiver()
        }
      ) +
      ggiraph::scale_fill_discrete_interactive(
        name = "fill.guide",
        data_id = function(x) x,
        tooltip = function(x) x,
        limits = levels(p_data$.category),
        drop = FALSE
      ) +
      ggiraph::scale_colour_discrete_interactive(
        guide = FALSE,
        drop = FALSE
      ) +
      scale_x_reorder(
        limits = rev,
        sep = if (needs_reorder) "___",
        x_axis_label_width = dots$x_axis_label_width
      ) +
      ggplot2::guides(
        fill = ggiraph::guide_legend_interactive(),
        colour = "none"
      )

    if (
      length(indep_vars) > 1L ||
        (length(indep_vars) >= 1L &&
          (dplyr::n_distinct(data$.variable_name) > 1 ||
            (dplyr::n_distinct(data$.variable_name) == 1 &&
              isFALSE(dots$hide_axis_text_if_single_variable))))
    ) {
      if (isFALSE(dots$inverse)) {
        lab <- dep_var
        p$data[[lab]] <- strip_wrap_var(p$data[[lab]], width = dots$strip_width)

        p <- p +
          ggiraph::facet_grid_interactive(
            rows = ggplot2::vars(.data[[dep_var]]),
            labeller = ggiraph::labeller_interactive(
              .mapping = ggplot2::aes(
                data_id = .data[[lab]],
                tooltip = .data[[lab]]
              )
            ),
            interactive_on = "text",
            switch = "y",
            scales = "free",
            space = "free_y"
          )
      } else if (isTRUE(dots$inverse)) {
        for (lab in indep_vars) {
          p$data[[lab]] <- strip_wrap_var(
            p$data[[lab]],
            width = dots$strip_width
          )
        }

        p <- p +
          ggiraph::facet_grid_interactive(
            rows = ggplot2::vars(!!!rlang::syms(indep_vars)),
            labeller = ggiraph::labeller_interactive(
              .mapping = ggplot2::aes(
                data_id = .data[[indep_vars[1]]],
                tooltip = .data[[indep_vars[1]]]
              )
            ),
            interactive_on = "text",
            switch = "y",
            scales = "free_y",
            space = "free_y"
          )
      }
    }

    if (!is.null(side)) {
      # From the data of the figure, whose labels of the facets are wrapped
      # by now
      side_by <- intersect(
        unique(c(".variable_name", x_col, x_axis_var, dep_var, indep_vars)),
        names(p$data)
      )
      p <- p +
        ggplot2::geom_text(
          data = side_text_data(
            p$data,
            side_columns,
            positions = side$positions,
            by = side_by,
            decimal_symbol = dots$data_label_decimal_symbol %||% "."
          ),
          mapping = ggplot2::aes(
            x = .data[[x_col]],
            y = .data$.side_y,
            label = .data$.side_label
          ),
          inherit.aes = FALSE,
          na.rm = TRUE,
          show.legend = FALSE
        ) +
        ggplot2::theme(axis.ticks.x.top = ggplot2::element_blank())
      # For fig_height_h_barchart2(): the headings take room above the bars
      attr(p$data, "side_heading_lines") <-
        max(stringi::stri_count_fixed(side$headings, "\n") + 1L)
    }

    # The axis is titled by the variable, not by the key that places the
    # bars (#742)
    if (!identical(x_col, x_axis_var)) {
      p <- p + ggplot2::labs(x = x_axis_var)
    }

    p <- attach_dep_label_prefix(p, dots$main_question)
    p <- attach_dep_label_hidden(p, dep_label_is_hidden)
    if (isFALSE(dots$vertical) && length(levels(p$data[[".category"]])) > 0) {
      p + ggplot2::coord_flip()
    } else {
      p
    }
  }

# Text for a glue template: braces doubled, so that glue prints them, and
# double quotes and backslashes taken out, as they would end the
# alert("...") of the text shown on click (#666)
escape_glue_text <- function(x) {
  x <- gsub("[\"\\\\]", "", x)
  x <- gsub("{", "{{", x, fixed = TRUE)
  gsub("}", "}}", x, fixed = TRUE)
}
