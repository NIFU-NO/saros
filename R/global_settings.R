#' Get Global Options for saros-functions
#'
#' @inheritParams global_settings_set
#'
#' @return List with options in R
#' @export
#'
#' @examples global_settings_get()
global_settings_get <- function(fn_name = "makeme") {
  store <- settings_store_name(fn_name)
  getOption("saros")[[paste0(store, "_defaults")]]
}

#' Get Global Options for saros-functions
#'
#' @param fn_name String, the name of the function whose settings to get, set
#'   or reset. One of `"makeme"`, `"make_link"`, `"n_range"`,
#'   `"fig_height_h_barchart"`, `"girafe"`, `"ggsaver"`,
#'   `"get_fig_title_suffix_from_ggplot"`, `"txt_from_cat_mesos_plots"`,
#'   `"insert_text"` and `"crowd_tables_as_tabset"`. `"n_range"` and
#'   `"n_rng"` are two names for the same settings, which [n_range()] and
#'   [n_range2()] read. Any other name is an error.
#' @param new List of arguments (see `?make_link()`, `?makeme()`, `fig_height_h_barchart()`)
#' @param quiet Flag. If `FALSE` (default), informs about what has been set.
#' @param null_deletes Flag. If `FALSE` (default), `NULL` elements in `new`
#'    become `NULL` elements in the option. Otherwise, the corresponding element,
#'    if present, is deleted from the option.
#'
#' @details `new` is laid over the settings stored for `fn_name`. When none
#'   are stored, as after `options(saros = NULL)`, it is laid over the
#'   package defaults, which [global_settings_reset()] restores.
#'
#' @return Invisibly returned list of old and new values.
#' @export
#'
#' @examples
#' global_settings_set(new = list(digits = 2))
#' global_settings_get()$digits
#'
#' # Back to the defaults
#' global_settings_reset()
global_settings_set <- function(
  new,
  fn_name = "makeme",
  quiet = FALSE,
  null_deletes = FALSE
) {
  # A `new` that was not a list failed in utils::modifyList() (#710)
  check_arg(
    new,
    validate_rule(
      function(x) is.list(x) && (length(x) == 0 || rlang::is_named(x)),
      "a named list"
    )
  )
  check_arg(quiet, validate_bool_rule())
  check_arg(null_deletes, validate_bool_rule())
  store <- settings_store_name(fn_name)
  saros_options <- getOption("saros", list())
  current_options <- saros_options[[paste0(store, "_defaults")]]
  # Nothing is stored once the option has been cleared, as by
  # options(saros = NULL): start from the package defaults, as
  # global_settings_reset() would leave them (#689)
  base_options <- current_options
  if (is.null(base_options)) {
    base_options <- .saros.env[[paste0(store, "_defaults")]]
  }
  updated_options <- utils::modifyList(
    base_options,
    new,
    keep.null = !null_deletes
  )
  saros_options[[paste0(store, "_defaults")]] <- updated_options
  options(saros = saros_options)
  if (isFALSE(quiet)) {
    msg_part <- paste0("options('saros')$", store, "_defaults")
    cli::cli_inform("{.arg {msg_part}} has now been set.")
  }
  invisible(list(old = current_options, new = updated_options))
}

#' Reset Global Options for saros-functions
#'
#' @inheritParams global_settings_set
#' @return Invisibly returned list of old and new values.
#' @export
#'
#' @examples global_settings_reset()
global_settings_reset <- function(fn_name = "makeme", quiet = FALSE) {
  store <- settings_store_name(fn_name)
  saros_options <- getOption("saros", list())
  old <- saros_options[[paste0(store, "_defaults")]]
  saros_options[[paste0(store, "_defaults")]] <- .saros.env[[paste0(
    store,
    "_defaults"
  )]]
  options(saros = saros_options)
  msg_part <- paste0("options('saros')$", store, "_defaults")
  if (isFALSE(quiet)) {
    cli::cli_inform("{.arg {msg_part}} has now been reset to package defaults.")
  }
  invisible(list(
    old = old,
    new = saros_options[[paste0(store, "_defaults")]]
  ))
}

# The settings store that `fn_name` refers to, or an error that lists the
# names there are (#652). n_range() reads the settings of the internal
# n_rng(), so "n_range" is another name for that store. Without the check, a
# name with a typo failed in utils::modifyList() for global_settings_set(),
# was reported as reset by global_settings_reset(), and gave NULL from
# global_settings_get().
settings_store_name <- function(fn_name, call = rlang::caller_env()) {
  if (!rlang::is_string(fn_name)) {
    cli::cli_abort(
      "{.arg fn_name} must be a single string, not {.obj_type_friendly {fn_name}}.",
      call = call
    )
  }
  store <- if (identical(fn_name, "n_range")) "n_rng" else fn_name
  stores <- settings_store_names()
  if (!store %in% stores) {
    cli::cli_abort(
      c(
        "{.arg fn_name} must be the name of a function with settings.",
        "x" = "You supplied {.val {fn_name}}.",
        "i" = "The names are {.or {.val {sort(c(stores, 'n_range'))}}}."
      ),
      call = call
    )
  }
  store
}

settings_store_names <- function() {
  sub("_defaults$", "", ls(.saros.env, pattern = "_defaults$"))
}
