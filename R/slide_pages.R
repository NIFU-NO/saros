# Figures on PowerPoint slides
#
# A slide has one size, and a page of a report has any. When knitr renders to
# PowerPoint, a figure is therefore at most as tall as the default figure of
# the document, `fig-height` in its YAML, and girafe() divides a bar chart that
# needs more over several figures, which go on a slide each.

#' Height of a figure that fits a slide
#'
#' @return The height in inches, or `NULL` when knitr does not render to
#'   PowerPoint.
#' @keywords internal
slide_fig_height <- function() {
  if (
    !isTRUE(getOption("knitr.in.progress")) ||
      !identical(knitr::pandoc_to(), "pptx")
  ) {
    return(NULL)
  }
  height <- knitr::opts_chunk$get("fig.height")
  if (is.numeric(height) && length(height) == 1 && !is.na(height)) height
}

#' Limit a figure height to that of a slide
#'
#' @param height Number, the height in inches.
#' @return `height`, or the height of a slide when that is less and knitr
#'   renders to PowerPoint.
#' @keywords internal
cap_to_slide <- function(height) {
  min(c(height, slide_fig_height()))
}

#' Divide a figure over slides
#'
#' Only a chart with horizontal bars, boxes or violins is divided: one with a
#' discrete x-axis and [ggplot2::coord_flip()], as `makeme()` makes, without
#' facets or with facets in rows. A figure that [fig_height_h_barchart()] gave
#' less than the height of a slide fits it and is not divided.
#'
#' @param p A ggplot2 object.
#' @return `p`, or an object of class `saros_slide_pages`, a list with a ggplot2
#'   object for each slide, when `p` needs more than one.
#' @keywords internal
split_to_slides <- function(p) {
  slide <- slide_fig_height()
  height <- knitr::opts_current$get("fig.height") %||% slide
  if (is.null(slide) || height < slide) {
    return(p)
  }
  pages <- slide_pages(p, height = height)
  if (length(pages) < 2) p else structure(pages, class = "saros_slide_pages")
}

#' @export
print.saros_slide_pages <- function(x, ...) {
  for (page in x) {
    print(page)
  }
  invisible(x)
}

# The figures for slides of `height` inches, or list(p)
slide_pages <- function(p, height) {
  rows <- slide_rows(p)
  if (is.null(rows) || nrow(rows) < 2) {
    return(list(p))
  }

  built <- ggplot2::ggplot_build(p)
  rows <- top_down(rows, built)
  theme <- ggplot2::theme_get() + p$theme
  inches <- function(x) {
    sum(grid::convertHeight(x, "in", valueOnly = TRUE))
  }
  # What is on every slide: the legend, the axis and the margins. The panels
  # themselves have no fixed height, and count as 0.
  spacing <- ggplot2::calc_element("panel.spacing.y", theme)
  spacing <- if (is.null(spacing)) 0 else inches(spacing)
  # Numbered from the top. By number, as the label of a facet can be NA.
  facet <- match(rows$facet, unique(rows$facet))
  fixed <- inches(ggplot2::ggplot_gtable(built)$heights) -
    spacing * (max(facet) - 1)
  available <- height - fixed

  row_heights <- pmax(
    text_height(rows$label, theme_text_size(theme, "axis.text.y")),
    min_row_height(p)
  )
  strip_heights <- text_height(
    as.character(rows$facet[!duplicated(facet)]),
    theme_text_size(theme, "strip.text.y.left")
  )
  facet_heights <- spacing +
    pmax(
      as.vector(tapply(row_heights, facet, sum)),
      if (inherits(p$facet, "FacetNull")) 0 else strip_heights
    )

  # Divided between the facets. Only a facet too tall for a slide of its own
  # is divided between its bars.
  too_tall <- (facet_heights > available)[facet]
  block <- ifelse(too_tall, paste(facet, seq_along(facet)), facet)
  block <- match(block, unique(block))
  first <- !duplicated(block)
  block_heights <- ifelse(
    too_tall[first],
    row_heights[first],
    facet_heights[facet[first]]
  )

  page <- assign_pages(block_heights, available)[block]
  if (max(page) == 1) {
    return(list(p))
  }

  # The axis of the values is the same on every slide
  value_range <- range(unlist(lapply(
    built$layout$panel_scales_y,
    function(scale) scale$range$range
  )))
  if (is_int_plot_html(p$data) && is.null(p$scales$get_scales("x"))) {
    # Room for the label below the lowest box
    p <- p +
      ggplot2::scale_x_discrete(
        expand = ggplot2::expansion(add = c(1.2, 0.6))
      )
  }
  lapply(seq_len(max(page)), function(i) {
    subset_plot(p, rows$key[page == i]) +
      ggplot2::expand_limits(y = value_range)
  })
}

# The bars of a chart, one row for each: the facet, the bar, its label and a
# key. NULL for a chart that is not divided.
slide_rows <- function(p) {
  if (!inherits(p$coordinates, "CoordFlip") || !is.data.frame(p$data)) {
    return(NULL)
  }
  if (inherits(p$facet, "FacetGrid")) {
    if (length(p$facet$params$cols) > 0) {
      return(NULL)
    }
  } else if (!inherits(p$facet, "FacetNull")) {
    return(NULL)
  }
  x <- plot_x(p, p$data)
  if (!(is.factor(x) || is.character(x)) || length(x) != nrow(p$data)) {
    return(NULL)
  }
  x <- as.factor(x)
  facet <- plot_facet(p, p$data)
  rows <- unique(data.frame(facet = facet, x = x, key = bar_key(facet, x)))
  rows <- rows[order(rows$facet, rows$x), ]
  scale <- p$scales$get_scales("x")
  rows$label <- as.character(rows$x)
  if (is.function(scale$labels)) {
    rows$label <- as.character(scale$labels(rows$label))
  }
  rows
}

# The rows in the order they are drawn, from the top. In a flipped plot the
# axis starts at the bottom, and makeme() reverses it for bars and not for box
# plots.
top_down <- function(rows, built) {
  for (scale in built$layout$panel_scales_x) {
    drawn <- match(scale$get_limits(), levels(rows$x))
    if (length(drawn) > 1) {
      if (!is.unsorted(drawn)) {
        rows <- rows[order(rows$facet, -as.integer(rows$x)), ]
      }
      break
    }
  }
  rows
}

# The least height in inches of a bar with a legible label. Bars side by side,
# as those of counts, need it for each category, and the label of a box plot
# is below the box.
min_row_height <- function(p) {
  if (is_int_plot_html(p$data)) {
    return(24 / 72)
  }
  dodged <- vapply(
    p$layers,
    function(layer) {
      inherits(layer$position, "PositionDodge") &&
        inherits(layer$geom, "GeomRect")
    },
    logical(1)
  )
  if (any(dodged)) {
    return(max(14, 10 * length(get_fill_levels(p))) / 72)
  }
  14 / 72
}

plot_x <- function(p, data) {
  tryCatch(
    rlang::eval_tidy(p$mapping$x, data = data),
    error = function(e) NULL
  )
}

# The facet of each row of `data`, as a factor in the order of the panels
plot_facet <- function(p, data) {
  vars <- if (inherits(p$facet, "FacetGrid")) p$facet$params$rows
  if (length(vars) == 0) {
    return(factor(rep("all", nrow(data))))
  }
  values <- lapply(vars, function(v) as.factor(rlang::eval_tidy(v, data)))
  if (length(values) == 1) {
    return(addNA(droplevels(values[[1]]), ifany = TRUE))
  }
  interaction(unname(values), sep = "\n", drop = TRUE, lex.order = TRUE)
}

bar_key <- function(facet, x) {
  paste(facet, x, sep = "\r")
}

# Only the bars in `keys`, in the data of the plot and in those of its layers
subset_plot <- function(p, keys) {
  keep <- function(data) {
    x <- plot_x(p, data)
    facet <- tryCatch(plot_facet(p, data), error = function(e) NULL)
    # A layer without the variables of the axis and the facets, as a line for
    # the mean, is on every slide
    if (length(x) != nrow(data) || length(facet) != nrow(data)) {
      return(data)
    }
    out <- data[bar_key(facet, x) %in% keys, , drop = FALSE]
    for (name in setdiff(names(attributes(data)), names(attributes(out)))) {
      attr(out, name) <- attr(data, name)
    }
    out
  }
  p$layers <- lapply(p$layers, function(layer) {
    if (!is.data.frame(layer$data) || nrow(layer$data) == 0) {
      return(layer)
    }
    # A copy, as a layer is changed in place. It looks up what it inherits
    # from by the name `layer`, which therefore must not be assigned to.
    ggplot2::ggproto(NULL, layer, data = keep(layer$data))
  })
  p$data <- keep(p$data)
  p
}

# Page numbers for blocks in order: on as few pages as possible, and divided
# as evenly as possible, so that the last page is not left with a single bar.
# A block taller than a page gets a page of its own.
assign_pages <- function(heights, available) {
  n <- length(heights)
  heights <- pmin(heights, available)
  # The least number of pages, and among those the least sum of squared
  # heights, for the blocks from `i` to the last
  pages <- c(rep(Inf, n), 0)
  squares <- c(rep(Inf, n), 0)
  last <- integer(n)
  for (i in rev(seq_len(n))) {
    height <- 0
    for (j in i:n) {
      height <- height + heights[j]
      if (height > available + 1e-8) {
        break
      }
      n_pages <- 1 + pages[j + 1]
      square <- height^2 + squares[j + 1]
      if (
        n_pages < pages[i] || (n_pages == pages[i] && square < squares[i])
      ) {
        pages[i] <- n_pages
        squares[i] <- square
        last[i] <- j
      }
    }
  }
  page <- integer(n)
  i <- 1
  number <- 1L
  while (i <= n) {
    page[i:last[i]] <- number
    i <- last[i] + 1
    number <- number + 1L
  }
  page
}

theme_text_size <- function(theme, element) {
  size <- ggplot2::calc_element(element, theme)$size
  if (is.null(size)) 0 else as.numeric(size)
}

# Height in inches of text of `size` points, with a little space around it
text_height <- function(labels, size) {
  labels <- ifelse(is.na(labels), "", labels)
  lines <- stringi::stri_count_fixed(labels, "\n") + 1L
  (size * (1 + 0.9 * (lines - 1)) + 4) / 72
}
