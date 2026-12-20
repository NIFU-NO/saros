#' @export
make_content.theme_plot_html <- function(...) {
  dots <- rlang::list2(...)
  summary <- dots$data_summary
  share <- identical(dots$theme_score, "share")
  value <- theme_score_value(summary$.score, share, dots$digits)
  label <- formatC(
    value,
    format = "f",
    digits = dots$digits,
    decimal.mark = dots$data_label_decimal_symbol
  )
  # The first theme at the top
  themes <- strip_wrap_var(summary$.theme, width = dots$x_axis_label_width)
  plot_data <- data.frame(
    .theme = summary$.theme,
    .theme_label = factor(themes, levels = rev(unique(themes))),
    .score = value,
    .label = label,
    .n = summary$.n,
    .tooltip = paste0(
      summary$.theme,
      ": ",
      label,
      " (",
      dots$translations$table_heading_n,
      " = ",
      summary$.n,
      ")"
    ),
    stringsAsFactors = FALSE
  )

  fill <- if (is.character(dots$colour_palette)) {
    dots$colour_palette[[1]]
  } else if (is.function(dots$colour_palette)) {
    dots$colour_palette(1)[[1]]
  } else {
    "grey35"
  }

  out <- ggplot2::ggplot(
    plot_data,
    mapping = ggplot2::aes(
      x = .data[[".theme_label"]],
      y = .data[[".score"]]
    )
  ) +
    ggiraph::geom_col_interactive(
      mapping = ggplot2::aes(
        tooltip = .data[[".tooltip"]],
        data_id = .data[[".theme"]]
      ),
      fill = fill
    ) +
    ggplot2::geom_text(
      mapping = ggplot2::aes(label = .data[[".label"]]),
      hjust = if (isTRUE(dots$vertical)) 0.5 else -0.2,
      vjust = if (isTRUE(dots$vertical)) -0.5 else 0.5
    ) +
    ggplot2::scale_y_continuous(
      limits = if (share) c(0, 100),
      expand = ggplot2::expansion(mult = c(0, 0.12))
    ) +
    ggplot2::labs(x = NULL, y = NULL)
  if (isFALSE(dots$vertical)) {
    out <- out + ggplot2::coord_flip(clip = "off")
  }
  out
}
