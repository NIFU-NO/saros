#' @export
make_content.cat_plot_docx <-
  function(...) {
    dots <- rlang::list2(...)

    data <- dots$data_summary

    # Nothing to draw: an empty data frame, as from the Word tables, and with
    # `docx_path` an empty Word document. It stopped with "missing value where
    # TRUE/FALSE needed" (#736).
    if (is.null(data) || nrow(data) == 0) {
      return(docx_output(data.frame(), dots))
    }

    # Pull girafe global settings for color consistency
    girafe_settings <- global_settings_get(fn_name = "girafe")

    # Get category levels
    cat_levels <- levels(data[[".category"]])

    # Resolve colors using shared logic from utils_girafe.R
    color_info <- resolve_category_colors(cat_levels, girafe_settings)

    # Extract resolved values
    checkbox <- color_info$checkbox
    cat_levels <- color_info$cat_levels
    colour_palette <- color_info$colour_palette

    # Apply checkbox transformations to data
    if (checkbox) {
      data <- data |>
        dplyr::mutate(
          .category = forcats::fct_relevel(
            .data$.category,
            cat_levels[1],
            cat_levels[2]
          ),
          .data_label = ifelse(
            .data$.category == girafe_settings$not_checked,
            "",
            .data$.data_label
          )
        )
    }

    indep_vars <- get_indep_col_names(data)

    hide_axis_text <-
      isTRUE(dots$hide_axis_text_if_single_variable) &&
      length(indep_vars) == 0 &&
      dplyr::n_distinct(data[[".variable_label"]]) == 1

    if (isTRUE(hide_axis_text)) {
      # Keep the label for later retrieval; see make_content.cat_plot_html()
      # for why a label add_n_to_label() already stored is kept (#624).
      if (!".variable_label_original" %in% colnames(data)) {
        data[[".variable_label_original"]] <- data[[".variable_label"]]
      }
      data[[".variable_label"]] <- ""
    }

    # An mschart has no facets: with the independent variable on the axis, a
    # single dependent variable's label is not drawn at all.
    dep_label_is_hidden <-
      isTRUE(hide_axis_text) ||
      (length(indep_vars) == 1 &&
        isFALSE(dots$inverse) &&
        dplyr::n_distinct(data$.variable_name) == 1)

    percentage <- dots$data_label %in% c("percentage", "percentage_bare")
    prop_family <- dots$data_label %in%
      c("percentage", "percentage_bare", "proportion")

    fp_text_settings <-
      lapply(colour_palette, function(color) {
        officer::fp_text(
          font.size = dots$label_font_size,
          color = hex_bw(color, na_colour = dots$colour_na),
          font.family = dots$font_family
        )
      })

    fp_text_settings <- fp_text_settings[seq_len(dplyr::n_distinct(
      data[[".category"]],
      na.rm = TRUE
    ))]

    blank_border <- officer::fp_border(style = "none")

    main_text <- officer::fp_text(
      font.size = dots$main_font_size,
      font.family = dots$font_family
    )

    x <- if (length(indep_vars) == 1 && isFALSE(dots$inverse)) {
      indep_vars
    } else {
      ".variable_label"
    }

    m <- mschart::ms_barchart(
      data = data,
      y = ".count",
      x = x,
      group = ".category",
      labels = ".data_label"
    )

    # Determine chart style based on freq parameter
    # freq=FALSE means proportion/percentage plots (stacked)
    # freq=TRUE means frequency plots (dodged)
    if (percentage || isFALSE(dots$freq)) {
      m <- mschart::as_bar_stack(x = m, percent = percentage)
      overlap <- 100
      gap_width <- 50
    } else {
      # Frequency plot settings
      overlap <- -40
      gap_width <- 150
    }

    m <- mschart::chart_settings(
      x = m,
      dir = if (dots$vertical) "vertical" else "horizontal",
      overlap = overlap,
      gap_width = gap_width
    )

    m <- mschart::chart_data_fill(x = m, values = colour_palette)
    m <- mschart::chart_data_stroke(x = m, values = colour_palette)
    if (length(fp_text_settings) > 0) {
      m <- mschart::chart_labels_text(x = m, values = fp_text_settings)
    }
    m <- mschart::chart_labels(x = m, ylab = NULL, xlab = NULL, title = NULL)
    m <- mschart::chart_ax_x(x = m, major_tick_mark = "none")

    if (percentage) {
      m <- mschart::chart_ax_y(
        x = m,
        num_fmt = "0%",
        limit_min = 0,
        limit_max = 1
      )
      # Set major unit for axis breaks (0%, 25%, 50%, 75%, 100%)
      m$y_axis$major_unit <- 0.25
    }

    m <- mschart::chart_theme(
      x = m,
      legend_text = main_text,
      axis_text_x = main_text,
      axis_text_y = main_text,
      grid_major_line_x = blank_border,
      grid_major_line_y = blank_border,
      grid_minor_line_x = blank_border,
      grid_minor_line_y = blank_border,
      legend_position = if (checkbox) "n" else "b"
    )

    m <- attach_dep_label_hidden(m, dep_label_is_hidden)
    m <- attach_dep_label_prefix(m, dots$main_question)

    # The chart, written to a Word document with `docx_path` (#735)
    docx_output(m, dots, function(doc, chart) {
      mschart::body_add_chart(
        x = doc,
        chart = chart,
        pos = "after",
        width = get_docx_dims(doc)[["w"]],
        height = docx_plot_height(dots[["plot_height"]], doc)
      )
    })
  }
