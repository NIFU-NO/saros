#' Pull global plotting settings before displaying plot
#'
#' This function extends [ggiraph::girafe] by allowing colour palettes to be globally specified.
#' @param ggobj ggplot2-object.
#' @param ... Dots forwarded to [ggiraph::girafe()]
#' @param char_limit Integer. Number of characters to fit on a line of plot (legend-space). Will be
#'    replaced in the future with a function that guesses this.
#' @param label_wrap_width Integer. Number of characters fit on the axis text space before wrapping.
#' @param interactive Boolean. Whether to produce a ggiraph-plot with interactivity (defaults to TRUE)
#'    or a static ggplot2-plot.
#' @param palette_codes Optional list of character vectors. Each vector contains
#'   colours. Vectors can optionally be named, where names are categories and values
#'   are colours. The final character vector of the list is used as a fallback.
#'   Defaults to `NULL`.
#' @param priority_palette_codes Optional named character of categories (as names) with corresponding colours (as values) which are used first, whereupon the remaining unspecified categories are pulled from the last vector of `palette_codes`. Defaults to `NULL`.
#' @param ncol Optional integer or NULL.
#' @param byrow Whether to display legend keys by row or by column.
#' @param checked,not_checked Optional string. If specified and the fill categories of the plot matches these, a special plot is returned where not_checked is hidden. Its usefulness comes in plots which are intended for checkbox responses where unchecked is not always a conscious choice.
#' @param colour_2nd_binary_cat Optional string. Color for the second category in binary checkbox plots. When set together with `checked` and `not_checked`, reverses the category order so that `not_checked` appears second and receives this color. Ignored if checkbox criteria are not met.
#' @param pointsize,height_svg,width_svg See [ggiraph::girafe()].
#' @return A `girafe` htmlwidget from [ggiraph::girafe()] when `interactive = TRUE`,
#'   unless knitr renders a format other than HTML. Otherwise `ggobj`. In both
#'   cases the colours of the categories are set when the plot has a fill
#'   mapping; a plot without one, such as that of `theme_plot_html`, keeps its
#'   colours.
#'
#' @section PowerPoint:
#' When knitr renders to PowerPoint, a chart with horizontal bars or boxes that
#' is too tall for a slide is divided over several figures, which are printed
#' one after the other, with the same legend and the same axis. The questions
#' are kept whole: a question is only divided when its groups do not fit a slide
#' alone. The height of a slide is that of `fig-height` in the YAML of the
#' document. In this case `girafe()` returns a list of ggplot2-objects of class
#' `saros_slide_pages`. The Quarto format `saros-pptx`, which saros.base 2.x
#' adds to a project, sets the size of the figures and gives each a slide.
#' @export
#'
#' @examples
#' plot <- makeme(data = ex_survey, dep = b_1)
#' girafe(plot)
girafe <- function(
  ggobj,
  ...,
  char_limit = 200,
  label_wrap_width = 80,
  interactive = TRUE,
  palette_codes = NULL,
  priority_palette_codes = NULL,
  ncol = NULL,
  byrow = TRUE,
  colour_2nd_binary_cat = NULL,
  checked = NULL,
  not_checked = NULL,
  width_svg = NULL,
  height_svg = NULL,
  pointsize = 12
) {
  # Check global settings, then provided settings, and finally resort to defaults.
  args <- check_options(
    call = match.call(),
    ignore_args = .saros.env$ignore_args,
    defaults_env = global_settings_get(fn_name = "girafe"),
    default_values = formals(girafe)
  )

  # Validate parameters
  check_integerish(args$char_limit, min = 1, arg = "char_limit")
  check_bool(args$interactive, arg = "interactive")
  check_string(args$checked, null_allowed = TRUE, arg = "checked")
  check_string(args$not_checked, null_allowed = TRUE, arg = "not_checked")
  check_string(
    args$colour_2nd_binary_cat,
    null_allowed = TRUE,
    arg = "colour_2nd_binary_cat"
  )

  # Validate palette-related parameters (includes label_wrap_width, ncol, byrow)
  validate_palette_params(
    palette_codes = args$palette_codes,
    priority_palette_codes = args$priority_palette_codes,
    label_wrap_width = args$label_wrap_width,
    ncol = args$ncol,
    byrow = args$byrow
  )

  # An object without `$data`, such as a number, failed with "$ operator is
  # invalid for atomic vectors" (#710)
  check_arg(
    ggobj,
    validate_rule(
      function(x) is.null(x) || ggplot2::is_ggplot(x) || is.list(x),
      "a ggplot2 object, a list with one, a data frame or `NULL`"
    )
  )

  if (is.null(ggobj) || length(ggobj$data) == 0) {
    return(invisible(data.frame()))
  }
  if (!ggplot2::is_ggplot(ggobj)) {
    if (
      is.list(ggobj) && length(ggobj) == 1 && ggplot2::is_ggplot(ggobj[[1]])
    ) {
      ggobj <- ggobj[[1]]
    } else {
      cli::cli_abort(
        "{.arg ggobj} must be either a ggplot2 object, list of ggplot2 objects (or NULL)."
      )
    }
  }

  fill_levels <- get_fill_levels(ggobj)

  checkbox <- FALSE
  priority_palette_codes <- args$priority_palette_codes

  if (!is.null(fill_levels)) {
    # Resolve colors using shared logic from utils_girafe.R
    color_info <- resolve_category_colors(
      cat_levels = fill_levels,
      girafe_settings = args
    )

    checkbox <- color_info$checkbox
    fill_levels <- color_info$cat_levels
    priority_palette_codes <- color_info$priority_palette_codes

    # Apply checkbox transformations to ggobj if needed
    if (checkbox) {
      ggobj <- convert_to_checkbox_plot(
        ggobj,
        checked = args$checked,
        not_checked = args$not_checked,
        colour_2nd_binary_cat = args$colour_2nd_binary_cat
      )
    }

    ggobj <-
      suppressMessages(
        ggobj +
          scale_discrete_special(
            palette_codes = args$palette_codes,
            lvls = fill_levels,
            ncol = args$ncol,
            byrow = args$byrow,
            label_wrap_width = args$label_wrap_width,
            priority_palette_codes = priority_palette_codes
          ) +
          ggplot2::guides(
            fill = if (isTRUE(checkbox)) {
              "none"
            } else {
              ggplot2::guide_legend(
                ncol = guess_legend_ncols(
                  ggobj = ggobj,
                  char_limit = args$char_limit
                )
              )
            }
          ),
        classes = "rlang_message"
      )
  }

  # A plot without fill levels, such as that of `theme_plot_html`, has no
  # palette or legend to set, but is made interactive all the same (#706).
  # In non-HTML knitr formats (typst, docx, pdf), return static ggplot
  # to avoid knitr:::html_screenshot() creating leftover temp directories
  # and to produce higher-quality native raster figures.
  in_knitr <- isTRUE(getOption("knitr.in.progress"))
  non_html_doc <- in_knitr && !knitr::is_html_output()

  if (isTRUE(args$interactive) && !non_html_doc) {
    ggiraph::girafe(
      ggobj = ggobj,
      pointsize = args$pointsize,
      width_svg = args$width_svg,
      height_svg = args$height_svg,
      ...
    )
  } else {
    # A chart too tall for a slide goes on several
    split_to_slides(ggobj)
  }
}
