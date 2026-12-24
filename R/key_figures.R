#' Table with the Key Figures of a Mesos Group
#'
#' @description
#' A mesos report often opens with facts about the group, such as the number
#' of students, the number invited and the response rate. `key_figures()`
#' takes one table with the figures of all groups, and gives those of the
#' group the report is about.
#'
#' @param data *Figures of all groups*
#'
#'   `obj:<data.frame>` // Required
#'
#'   One row for each figure of each group, in the columns:
#'
#'   - `mesos_var`: the mesos variable, as in the argument `mesos_var`.
#'   - `mesos_group`: the group, as in the argument `mesos_group`. `NA` for
#'     the total.
#'   - `title`: the name to show for the group, which can differ from its
#'     value, such as for a programme code. With `NA`, the value is shown.
#'   - `label`: what the figure is, such as `"Response rate"`.
#'   - `value`: the figure as it is to be shown, such as `"45 %"`.
#'
#'   Numbers are shown as they are, without rounding.
#'
#' @param mesos_var,mesos_group *The group to show*
#'
#'   `scalar<character>` // *default:* `NULL` (`optional`)
#'
#'   As in [makeme()], often `params$mesos_var` and `params$mesos_group`.
#'   Without `mesos_group`, as in a national report, the total is shown.
#'   A row of the total with `NA` in the column `mesos_var` belongs to every
#'   mesos variable.
#'
#' @param total *Whether to show the total beside the group*
#'
#'   `scalar<logical>` // *default:* `FALSE` (`optional`)
#'
#' @return A data frame to print, for instance with `gt::gt()` or
#'   `knitr::kable()`. It has a row for each figure, in the order of `data`.
#'   The first column has the labels, and the next the figures of the group,
#'   headed by its title. With `total = TRUE` the last column has the total.
#'   A figure that only one of them has leaves an empty cell.
#'
#'   Without any figures to show, there is a warning that names the group,
#'   and the data frame has one cell, which tells the reader so.
#'
#'   The heading of the labels, the heading of the total and the text for the
#'   reader are the `translations` entries `table_heading_key_figure`,
#'   `crowd_all` and `key_figures_none` of [makeme()], as set with
#'   [global_settings_set()] or [global_settings_set_language()].
#'
#' @export
#' @examples
#' figures <- data.frame(
#'   mesos_var = "f_uni",
#'   mesos_group = rep(c("Uni of A", "Uni of B", NA), each = 2),
#'   title = rep(c("University of A", "University of B", NA), each = 2),
#'   label = c("Invited", "Response rate"),
#'   value = c("120", "45 %", "80", "61 %", "200", "51 %")
#' )
#' key_figures(figures, mesos_var = "f_uni", mesos_group = "Uni of A")
#' key_figures(
#'   figures,
#'   mesos_var = "f_uni",
#'   mesos_group = "Uni of A",
#'   total = TRUE
#' )
#'
#' # A national report
#' key_figures(figures)
key_figures <- function(
  data,
  mesos_var = NULL,
  mesos_group = NULL,
  total = FALSE
) {
  check_arg(data, validate_rule(is.data.frame, "a data frame"))
  cols <- c("mesos_var", "mesos_group", "title", "label", "value")
  missing_cols <- setdiff(cols, names(data))
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "{.arg data} lacks the {cli::qty(missing_cols)}column{?s} {.var {missing_cols}}.",
      "i" = "It needs {.var {cols}}."
    ))
  }
  check_arg(mesos_var, validate_string_rule(null_allowed = TRUE))
  check_arg(mesos_group, validate_string_rule(null_allowed = TRUE))
  check_arg(total, validate_bool_rule())
  if (!is.null(mesos_group) && is.null(mesos_var)) {
    cli::cli_abort(
      "{.arg mesos_var} is needed with {.arg mesos_group}: the mesos variable that {.val {mesos_group}} is a group of."
    )
  }

  translations <- merge_translations(
    list(),
    global = global_settings_get(fn_name = "makeme")$translations,
    default = eval(formals(makeme)$translations)
  )
  # Text in every column, also from a file where a column was read as numbers
  data <- as.data.frame(lapply(as.list(data)[cols], as.character))

  is_total <- is.na(data$mesos_group)
  if (!is.null(mesos_var)) {
    is_total <- is_total &
      (is.na(data$mesos_var) | data$mesos_var == mesos_var)
  }
  rows <- list()
  if (!is.null(mesos_group)) {
    is_group <- data$mesos_var %in% mesos_var &
      data$mesos_group %in% mesos_group
    title <- stats::na.omit(data$title[is_group])
    rows$group <- is_group
    names(rows) <- if (length(title) > 0) title[[1]] else mesos_group
  }
  if (is.null(mesos_group) || total) {
    rows <- c(rows, rlang::set_names(list(is_total), translations$crowd_all))
  }

  # The report is about the first column: the group, or else the total
  if (!any(!is.na(data$value[rows[[1]]]))) {
    about <- if (is.null(mesos_group)) {
      "the total"
    } else {
      cli::format_inline("{.val {mesos_group}} of {.var {mesos_var}}")
    }
    cli::cli_warn("There are no key figures for {about} in {.arg data}.")
    return(new_key_figures(
      list(translations$key_figures_none),
      names(rows)[[1]]
    ))
  }

  labels <- unique(data$label[Reduce(`|`, rows)])
  call <- rlang::current_env()
  values <- lapply(rows, function(row) {
    figures <- unique(data[row, c("label", "value")])
    twice <- unique(figures$label[duplicated(figures$label)])
    if (length(twice) > 0) {
      cli::cli_abort(
        c(
          "{.arg data} has different values for the same figure of the same group.",
          "x" = "{cli::qty(twice)}Figure{?s}: {.val {twice}}."
        ),
        call = call
      )
    }
    value <- figures$value[match(labels, figures$label)]
    ifelse(is.na(value), "", value)
  })
  new_key_figures(
    c(list(labels), values),
    c(translations$table_heading_key_figure, names(rows))
  )
}

# A data frame with these headings, which can hold spaces. gt::gt() needs
# them to differ.
new_key_figures <- function(columns, headings) {
  names(columns) <- make.unique(headings, sep = " ")
  as.data.frame(columns, optional = TRUE, stringsAsFactors = FALSE)
}
