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
#' @return String.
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
#' @return String.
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

  if (!rlang::is_string(args$folder)) {
    args$folder <- "."
  }
  if (!rlang::is_string(args$file_prefix)) {
    args$file_prefix <- ""
  }
  if (!fs::dir_exists(args$folder)) {
    cli::cli_warn(
      "The folder {.path {args$folder}} does not exist. Attempting to create it."
    )
    fs::dir_create(args$folder)
  }

  path <- fs::path(
    args$folder,
    paste0(args$file_prefix, rlang::hash(data), args$file_suffix)
  )

  # save_fn <- args$save_fn

  safe_file_write(
    {
      if (!file.exists(path)) {
        args$save_fn(data, path)
      }
      I(paste0(args$link_prefix, path, args$link_suffix))
    },
    path = path
  )
}
