#' Save data to a file and return a Markdown link
#'
#' The file is automatically named by a hash of the object, removing the need
#' to come up with unique file names inside a Quarto report. This has the
#' added benefit of reducing storage needs if the objects needing linking to
#' are identical, and all are stored in the same folder. It also allows the user
#' to download multiple files without worrying about accidentally overwriting them.
#'
#'
#' @inheritParams makeme
#'
#' @param data *Data or object*
#'
#'   `<data.frame|tbl|obj>`
#'
#'   Data frame if using a tabular data `save_fn`, or possibly any
#'   R object, if a serializing `save_fn` is provided (e.g. [saveRDS()]).
#'
#'   The data of an `int_plot_html` plot from [makeme()], `p$data`, holds the
#'   answer of each respondent. For it, the statistics that
#'   `makeme(type = "int_table_html")` gives for the same call are written
#'   instead.
#'
#' @param folder *Where to store file*
#'
#'   `scalar<character>` // *default:* `NULL` (`optional`)
#'
#'   `NULL` stores the file in the working directory, `"."`.
#'
#' @param file_prefix *File prefix*
#'
#'   `scalar<character>` // *default:* `NULL` (`optional`)
#'
#'   Put before the hash in the file name. `NULL` puts nothing there.
#'
#' @param file_suffix *File suffix*
#'
#'   `scalar<character>` // *default:* `".csv"` (`optional`)
#'
#'   Put after the hash in the file name. Include the dot before the
#'   extension.
#'
#' @param save_fn *Saving function*
#'
#'   `function` // *default:* `utils::write.csv`
#'
#'   Can be any saving/writing function. However, first argument must be
#'   the object to be saved, and the second must be the path. Hence,
#'   [ggplot2::ggsave()] must be wrapped in another function with `filename` and
#'   `object` swapped. See [ggsaver()] for an example of such a wrapper function.
#'
#' @param link_prefix *Link prefix*
#'
#'   `scalar<character>` // *default:* `"[download figure data]("` (`optional`)
#'
#'   Put before the path of the file in the link that is returned.
#'
#' @param link_suffix *Link suffix*
#'
#'   `scalar<character>` // *default:* `")"` (`optional`)
#'
#'   Put after the path of the file in the link that is returned.
#'
#'
#' @return The Markdown link to the file, as a string.
#' @export
#'
#' @examples
#' make_link(mtcars, folder = tempdir())
make_link <- function(
  data,
  folder = NULL,
  file_prefix = NULL,
  file_suffix = ".csv",
  save_fn = utils::write.csv,
  link_prefix = "[download figure data](",
  link_suffix = ")",
  ...
) {
  if (is.null(data)) {
    cli::cli_warn("{.arg data} should not be NULL. Returning NULL.")
    return(NULL)
  }

  UseMethod("make_link", data)
}


#' Save data to a file and return a Markdown link
#'
#' The file is automatically named by a hash of the object, removing the need
#' to come up with unique file names inside a Quarto report. This has the
#' added benefit of reducing storage needs if the objects needing linking to
#' are identical, and all are stored in the same folder. It also allows the user
#' to download multiple files without worrying about accidentally overwriting them.
#'
#'
#' @inheritParams make_link
#' @param separator_list_items *Separator string between multiple list items*
#'
#'   `scalar<character>` // *default:* `". "` (`optional`)
#'
#'
#' @export
#'
#' @examples
#' # A file and a link for each element of the list
#' make_link(
#'   list(head(mtcars), tail(mtcars)),
#'   folder = tempdir(),
#'   separator_list_items = " | "
#' )
make_link.list <- function(
  data,
  ...,
  folder = NULL,
  file_prefix = NULL,
  file_suffix = ".csv",
  save_fn = utils::write.csv,
  link_prefix = "[download figure data](",
  link_suffix = ")",
  separator_list_items = ". "
) {
  # Forward only the arguments given in the call, so that make_link() takes
  # the rest from global_settings_set(). Forward their values: forwarded as
  # expressions, they were evaluated away from the caller, where a variable
  # could lose to a function of the same name, such as `dir` (#697).
  given <- setdiff(
    names(match.call(expand.dots = FALSE))[-1],
    c("data", "...", "separator_list_items")
  )
  args <- c(list(...), mget(given, envir = environment()))

  # Call make_link() for each element in `data`
  out <- lapply(data, function(x) {
    args$data <- x
    do.call(make_link, args)
  })

  I(paste0(out, collapse = separator_list_items))
}


#' Save data to a file and return a Markdown link
#'
#' The file is automatically named by a hash of the object, removing the need
#' to come up with unique file names inside a Quarto report. This has the
#' added benefit of reducing storage needs if the objects needing linking to
#' are identical, and all are stored in the same folder. It also allows the user
#' to download multiple files without worrying about accidentally overwriting them.
#'
#'
#' @inheritParams make_link
#'
#'
#' @return The Markdown link to the file, as a string.
#' @export
#'
#' @examples
#' make_link(mtcars, folder = tempdir())
make_link.default <- function(
  data,
  ...,
  folder = NULL,
  file_prefix = NULL,
  file_suffix = ".csv",
  save_fn = utils::write.csv,
  link_prefix = "[download figure data](",
  link_suffix = ")"
) {
  args <-
    check_options(
      call = match.call(),
      ignore_args = c(.saros.env$ignore_args, "save_fn"),
      defaults_env = global_settings_get(fn_name = "make_link"),
      default_values = formals(make_link.default)
    )

  # Use the save_fn passed as argument (not from global settings)
  args$save_fn <- save_fn

  # A folder or prefix that was not a string used to become "." or "" (#710)
  for (arg in c("folder", "file_prefix")) {
    check_arg(args[[arg]], validate_string_rule(null_allowed = TRUE), arg = arg, global = TRUE)
  }
  for (arg in c("file_suffix", "link_prefix", "link_suffix")) {
    check_arg(args[[arg]], validate_string_rule(), arg = arg, global = TRUE)
  }
  check_arg(args$save_fn, validate_function_rule(), arg = "save_fn")

  if (is.null(args$folder)) {
    args$folder <- "."
  }
  if (is.null(args$file_prefix)) {
    args$file_prefix <- ""
  }
  if (!fs::dir_exists(args$folder)) {
    cli::cli_warn(
      "The folder {.path {args$folder}} does not exist. Attempting to create it."
    )
    fs::dir_create(args$folder)
  }

  data <- download_data(data)
  path <- fs::path(
    args$folder,
    paste0(args$file_prefix, rlang::hash(data), args$file_suffix)
  )

  # save_fn <- args$save_fn

  link <- safe_file_write(
    {
      if (!file.exists(path)) {
        args$save_fn(data, path)
      }
      I(paste0(args$link_prefix, path, args$link_suffix))
    },
    path = path
  )
  # safe_file_write() returns invisibly, so a chunk with make_link() alone
  # showed nothing (#741)
  link
}

#' The Data a Download Holds
#'
#' The data of an `int_plot_html` plot holds the answer of each respondent,
#' with their group of `indep`, which a download must not offer. `makeme()`
#' attaches the statistics of `int_table_html` for the same call to it, and
#' these are written instead (#715).
#'
#' @param data What [make_link()] was given.
#'
#' @return `data`, or the statistics attached to it.
#'
#' @keywords internal
download_data <- function(data) {
  if (!isTRUE(attr(data, "saros_row_level"))) {
    return(data)
  }
  summary <- attr(data, "saros_download")
  if (!is.data.frame(summary)) {
    cli::cli_abort(c(
      "x" = "The data of this figure holds the answer of each respondent, and is not written.",
      "i" = "Its summary statistics could not be made.",
      "i" = "For a table to download, call {.fn makeme} with {.code type = \"int_table_html\"} and the same arguments."
    ))
  }
  summary
}
