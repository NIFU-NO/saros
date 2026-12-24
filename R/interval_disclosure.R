# What the interval outputs show of small groups (#778): the minimum, maximum
# and outliers are answers of single respondents, and the median, MAD and IQR
# come close to it in a small group.

# The settings of a call. A direct call of make_content() without them gets
# the defaults of makeme().
interval_limits <- function(dots) {
  list(
    # [[ ]], as `$` would match partially (#756)
    show_extremes = isTRUE(dots[["show_extremes"]]),
    median_min_n = dots[["hide_median_if_n_below"]] %||% 20,
    label = dots[["interval_label"]][1] %||% "median"
  )
}

# The medians, MADs and IQRs of a summary, `NA` for groups with too few valid
# answers
hide_small_medians <- function(data, median_min_n) {
  small <- is.na(data[["n_valid"]]) | data[["n_valid"]] < median_min_n
  for (col in intersect(c("median", "mad", "iqr"), names(data))) {
    data[[col]][small] <- NA
  }
  data
}

#' Fill the Tooltip of the Box Plots
#'
#' Internal helper (#778). The template takes the statistics in a fixed order,
#' so a statistic that is hidden is found by its place, in any language. The
#' part of the text with it is left out: the parts are the lines, and the
#' texts between commas. In a part that also has statistics that are shown,
#' the hidden ones are a dash.
#'
#' @param template A template for [sprintf()], such as `int_plot_tooltip` of
#'   `translations`.
#' @param stats Data frame with a column for each statistic, in the order of
#'   the template. Whole-number columns take one argument, and the others the
#'   number of digits and the value, as `%.*f` does.
#' @param hidden Logical matrix, the rows and columns of `stats`.
#' @param digits Number of decimal places.
#' @return Character vector, one text for each row of `stats`.
#' @keywords internal
fill_stat_template <- function(template, stats, hidden, digits = 2) {
  arguments <- function(row, keep) {
    unlist(
      lapply(which(keep), function(j) {
        value <- stats[[j]][row]
        if (is.integer(value)) list(value) else list(digits, value)
      }),
      recursive = FALSE
    )
  }
  fill <- function(row, template, keep) {
    do.call(sprintf, c(list(template), arguments(row, keep)))
  }
  rows <- seq_len(nrow(stats))
  # Arguments by number, as in "%2$.1f", cannot be left out of the call
  if (grepl("%[0-9]+\\$", template)) {
    for (j in seq_along(stats)) {
      stats[[j]][hidden[, j]] <- NA
    }
    return(vapply(rows, fill, character(1), template, rep(TRUE, ncol(stats))))
  }

  separator <- "\n|, "
  seps <- regmatches(template, gregexpr(separator, template))[[1]]
  parts <- regmatches(template, gregexpr(separator, template), invert = TRUE)[[1]]
  field <- "%%|%[-+ 0#]*(\\*|[0-9]+)?(\\.(\\*|[0-9]+))?[a-zA-Z]"
  found <- lapply(regmatches(parts, gregexpr(field, parts)), function(x) x != "%%")
  # The place of each field among the statistics
  place <- utils::relist(
    cumsum(unlist(found)),
    skeleton = lapply(found, as.integer)
  )

  vapply(
    rows,
    function(row) {
      off <- c(hidden[row, ], rep(FALSE, length(unlist(found))))
      keep_part <- rep(TRUE, length(parts))
      for (k in seq_along(parts)) {
        is_off <- found[[k]] & off[pmax(place[[k]], 1L)]
        if (any(is_off) && all(is_off[found[[k]]])) {
          keep_part[k] <- FALSE
        } else if (any(is_off)) {
          at <- gregexpr(field, parts[k])
          new <- regmatches(parts[k], at)[[1]]
          new[is_off] <- "-"
          regmatches(parts[k], at) <- list(new)
        }
      }
      kept <- which(keep_part)
      text <- ""
      for (i in seq_along(kept)) {
        # Between two parts, a line break if there was one between them
        sep <- if (i > 1) {
          between <- seps[seq(kept[i - 1], kept[i] - 1)]
          if ("\n" %in% between) "\n" else between[1]
        }
        text <- paste0(text, sep, parts[kept[i]])
      }
      n_fields <- sum(unlist(found))
      fill(row, text, !hidden[row, ] & seq_along(stats) <= n_fields)
    },
    character(1)
  )
}
