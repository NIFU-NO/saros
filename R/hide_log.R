# The hide log of makeme(hide_log = ) (#665): for each rendered document, a
# CSV file with a row for each question and crowd that the hide rules hide,
# and why, and another with the settings of the rules in each call (#516).
# See the section "Hide log" of ?makeme.

# The rows written in this R session, by file, with the render they belong
# to. An environment, as the package's `.saros.env` is a list that a
# function cannot change.
hide_log_state <- new.env(parent = emptyenv())

# The columns of the log, in their order. `hide_log_columns` adds to them.
hide_log_standard_columns <- c(
  "document",
  "chunk",
  "variable",
  "label",
  "mesos_var",
  "mesos_group",
  "crowd",
  "rule",
  "threshold",
  "value"
)

# The arguments that decide what is hidden, in the file of the settings
# (#516), in the order of its columns
hide_log_setting_args <- function() {
  c(
    threshold_args(),
    "hide_against_subtraction",
    "hide_for_all_crowds_if_hidden_for_crowd",
    "categories_treated_as_na",
    "hide_prop_numerator",
    "hide_prop_denominator",
    "hide_coverage_unit_var",
    "hide_coverage_units",
    "hide_coverage_unit_min_n"
  )
}

# The end of the name of the file of the settings, after the document
hide_log_settings_ext <- ".hide-settings.csv"

# The rule of `hide_log_columns`: NULL, or single values named by column,
# with names that are not taken by the log itself
is_hide_log_columns <- function(x) {
  if (is.null(x)) {
    return(TRUE)
  }
  if (is.atomic(x)) {
    x <- as.list(x)
  }
  rlang::is_bare_list(x) &&
    length(x) > 0 &&
    rlang::is_named(x) &&
    !anyDuplicated(names(x)) &&
    !any(
      names(x) %in%
        c(hide_log_standard_columns, "type", hide_log_setting_args())
    ) &&
    all(vapply(x, function(v) is.atomic(v) && length(v) == 1, logical(1)))
}

#' Rows of the Hide Log
#'
#' Internal helper for `makeme(hide_log = )` (#665). For each crowd asked
#' for, the dependent variables it does not show, the way
#' [process_crowd_data()] works them out: those its own rules hide, those the
#' target hides when the crowd is the others, and those hidden for a crowd in
#' `hide_for_all_crowds_if_hidden_for_crowd`.
#'
#' @param crowd_filtering The result of [initialize_crowd_filtering()].
#' @param args List of makeme function arguments.
#'
#' @return A data frame with the columns of the log except `document` and
#'   `chunk`, and those of `hide_log_columns`. One row for each variable and
#'   crowd, in the order of the crowds and of `dep`.
#'
#' @keywords internal
hide_log_rows <- function(crowd_filtering, args) {
  hidden_list <- crowd_filtering$hidden_list
  omitted_list <- crowd_filtering$omitted_cols_list

  by_crowd <- lapply(unique(args$crowd), function(crwd) {
    own <- hidden_list[[crwd]] %||% hidden_reasons()
    follows <- character()
    if (crwd %in% c("others", "parent") && "target" %in% names(omitted_list)) {
      follows <- setdiff(omitted_list[["target"]], own$variable)
    }
    linked <- setdiff(
      intersect(
        as.character(args$hide_for_all_crowds_if_hidden_for_crowd),
        names(omitted_list)
      ),
      crwd
    )
    by_linked <- setdiff(
      unique(unlist(omitted_list[linked])),
      c(own$variable, follows)
    )
    out <- rbind(
      own,
      hidden_reasons(
        follows,
        rep(paste0(crwd, "_follow", if (crwd == "parent") "s", "_target"), length(follows)),
        rep(NA, length(follows)),
        rep(NA, length(follows))
      ),
      hidden_reasons(
        by_linked,
        rep("hide_for_all_crowds_if_hidden_for_crowd", length(by_linked)),
        rep(NA, length(by_linked)),
        rep(NA, length(by_linked))
      )
    )
    out <- out[order(match(out$variable, args$dep)), , drop = FALSE]
    out$crowd <- rep(crwd, nrow(out))
    out
  })
  rows <- do.call(rbind, by_crowd)
  n <- nrow(rows)

  labels <- as.character(get_raw_labels(data = args$data, col_pos = rows$variable))
  out <- data.frame(
    variable = rows$variable,
    label = labels,
    mesos_var = rep(as.character(args$mesos_var %||% NA_character_), n),
    mesos_group = rep(as.character(args$mesos_group %||% NA_character_), n),
    crowd = rows$crowd,
    rule = rows$rule,
    threshold = rows$threshold,
    value = rows$value,
    stringsAsFactors = FALSE
  )
  rownames(out) <- NULL
  extra <- args$hide_log_columns
  for (nm in names(extra)) {
    out[[nm]] <- rep(as.character(extra[[nm]]), n)
  }
  out
}

#' Settings of the Hide Rules for the Hide Log
#'
#' Internal helper for `makeme(hide_log = )` (#516). The settings of the hide
#' rules in a call, whether given in the call, set with
#' [global_settings_set()] or left at their defaults.
#'
#' @param args List of makeme function arguments.
#'
#' @return A data frame with one row: `type`, `mesos_var`, `mesos_group`,
#'   `crowd`, a column for each of the arguments and those of
#'   `hide_log_columns`. All are text, as a threshold can differ between
#'   variables.
#'
#' @keywords internal
hide_log_settings <- function(args) {
  as_text <- function(x) {
    if (is.data.frame(x)) {
      return("data frame")
    }
    if (length(x) == 0) {
      return(NA_character_)
    }
    # Numbers one at a time, so that c(100, 0.5) does not become "100.0, 0.5"
    text <- if (is.numeric(x)) {
      vapply(
        unname(x),
        format,
        character(1),
        digits = 15,
        scientific = FALSE
      )
    } else {
      as.character(x)
    }
    nms <- names(x) %||% rep("", length(x))
    named <- !is.na(nms) & nzchar(nms)
    text[named] <- paste(nms[named], "=", text[named])
    paste(text, collapse = ", ")
  }
  values <- c(
    list(
      type = args[["type"]][1],
      mesos_var = args[["mesos_var"]],
      mesos_group = args[["mesos_group"]],
      crowd = unique(args[["crowd"]])
    ),
    # args[[ ]], not args$: a NULL setting is not in `args` (#753)
    lapply(
      rlang::set_names(hide_log_setting_args()),
      function(arg) args[[arg]]
    ),
    as.list(args[["hide_log_columns"]])
  )
  as.data.frame(
    lapply(values, as_text),
    stringsAsFactors = FALSE,
    check.names = FALSE,
    optional = TRUE
  )
}

#' Write to the Hide Log
#'
#' Internal helper for `makeme(hide_log = )` (#665). Adds the rows of a call
#' to the file of the document being rendered, `<hide_log>/<document>.csv`,
#' and the settings of the rules in the call to
#' `<hide_log>/<document>.hide-settings.csv` (#516). The first call of a render
#' replaces the files; the later calls add their rows to them, without
#' duplicates. At the console, it writes nothing.
#'
#' @param rows The result of [hide_log_rows()].
#' @param args List of makeme function arguments.
#' @param call The environment of the call, for errors.
#'
#' @return The path of the file, invisibly, or `NULL` when nothing was
#'   written.
#'
#' @keywords internal
write_hide_log <- function(rows, args, call = rlang::caller_env()) {
  place <- hide_log_place()
  if (is.null(place)) {
    cli::cli_inform(
      c(
        "i" = "{.arg hide_log} is set, but the log is only written when a document is rendered."
      ),
      .frequency = "once",
      .frequency_id = "saros_hide_log_console"
    )
    return(invisible(NULL))
  }
  # Not args$hide_log, which can match `hide_log_columns` partially (#753)
  folder <- hide_log_folder(args[["hide_log"]], place$project_dir)
  check_hide_log_folder(folder, place$project_dir, call = call)
  stem <- file.path(folder, fs::path_ext_remove(place$document))
  file <- paste0(stem, ".csv")
  sep <- if (identical(args$data_label_decimal_symbol, ",")) ";" else ","
  add_to_hide_log(rows, file, place = place, sep = sep)
  add_to_hide_log(
    hide_log_settings(args),
    paste0(stem, hide_log_settings_ext),
    place = place,
    sep = sep
  )
  invisible(file)
}

# Adds rows to a file of the log, after the document and the chunk
add_to_hide_log <- function(rows, file, place, sep = ",") {
  rows <- cbind(
    data.frame(
      document = rep(place$document, nrow(rows)),
      chunk = rep(place$chunk, nrow(rows)),
      stringsAsFactors = FALSE
    ),
    rows
  )
  # The rows of the earlier calls of the same render. A file not yet written
  # in this render, or written in another, is replaced. Quarto gives each
  # render its own QUARTO_EXECUTE_INFO; outside Quarto, every render in the
  # same R session counts as one.
  state <- hide_log_state[[file]]
  if (!is.null(state) && identical(state$render, place$render)) {
    rows <- unique(vctrs::vec_rbind(state$rows, rows))
  }
  assign(file, list(render = place$render, rows = rows), envir = hide_log_state)

  fs::dir_create(fs::path_dir(file))
  write_hide_log_file(rows, file, sep = sep)
  invisible(file)
}

# Where the call is: the document, as a path in the Quarto project, the
# chunk label, the project folder and the render. NULL outside a render.
hide_log_place <- function() {
  doc_file <- Sys.getenv("QUARTO_DOCUMENT_FILE")
  in_knitr <- isTRUE(getOption("knitr.in.progress"))
  if (!nzchar(doc_file) && !in_knitr) {
    return(NULL)
  }
  project_dir <- Sys.getenv("QUARTO_PROJECT_DIR")
  if (nzchar(doc_file)) {
    doc_dir <- Sys.getenv("QUARTO_DOCUMENT_PATH")
    path <- if (nzchar(doc_dir)) file.path(doc_dir, doc_file) else doc_file
    document <- if (nzchar(project_dir) && path_is_within(path, project_dir)) {
      as.character(fs::path_rel(path_tidy_abs(path), path_tidy_abs(project_dir)))
    } else {
      basename(doc_file)
    }
  } else {
    document <- basename(knitr::current_input() %||% "document")
  }
  chunk <- NULL
  if (isNamespaceLoaded("knitr")) {
    chunk <- knitr::opts_current$get("label")
  }
  list(
    document = document,
    chunk = if (rlang::is_string(chunk)) chunk else NA_character_,
    project_dir = project_dir,
    render = Sys.getenv("QUARTO_EXECUTE_INFO")
  )
}

# The folder of the log. A relative path is taken from the project folder,
# when there is one, so that every document of a project writes to the same
# folder: Quarto runs each document in its own folder.
hide_log_folder <- function(folder, project_dir) {
  if (nzchar(project_dir) && !fs::is_absolute_path(folder)) {
    folder <- file.path(project_dir, folder)
  }
  as.character(path_tidy_abs(folder))
}

# The log must not be published with the report: its values are what the
# hide rules keep from the readers.
check_hide_log_folder <- function(folder, project_dir, call = rlang::caller_env()) {
  for (out_dir in quarto_output_dirs(project_dir)) {
    if (path_is_within(folder, out_dir)) {
      cli::cli_abort(
        c(
          "{.arg hide_log} must not be inside the output folder of the Quarto project.",
          "x" = "{.path {folder}} is inside {.path {out_dir}}, which is published.",
          "i" = "The log has the values that the {.code hide_for_crowd_if_*} rules keep from the readers. Choose a folder outside {.path {out_dir}}."
        ),
        call = call
      )
    }
  }
  invisible(folder)
}

# The output folders of a Quarto project: the `output-dir` of _quarto.yml
# and of the active profiles, or else the default of the project type. None
# for a project that renders next to its sources.
quarto_output_dirs <- function(project_dir) {
  if (!nzchar(project_dir)) {
    return(character())
  }
  profiles <- trimws(strsplit(Sys.getenv("QUARTO_PROFILE"), ",")[[1]])
  profiles <- profiles[nzchar(profiles)]
  stems <- c("_quarto", paste0("_quarto-", profiles))
  files <- file.path(
    project_dir,
    paste0(rep(stems, each = 2), c(".yml", ".yaml"))
  )
  files <- files[file.exists(files)]

  dirs <- character()
  type <- NULL
  for (f in files) {
    fields <- quarto_project_fields(readLines(f, warn = FALSE, encoding = "UTF-8"))
    dirs <- c(dirs, fields$output_dir)
    type <- fields$type %||% type
  }
  if (length(dirs) == 0 && !is.null(type)) {
    dirs <- switch(
      type,
      website = "_site",
      book = "_book",
      manuscript = "_manuscript",
      character()
    )
  }
  # "." renders into the project folder itself, like a project without an
  # output folder
  dirs <- unique(dirs[nzchar(dirs) & !dirs %in% c(".", "./")])
  dirs <- ifelse(
    fs::is_absolute_path(dirs),
    dirs,
    file.path(project_dir, dirs)
  )
  as.character(path_tidy_abs(dirs))
}

# `output-dir` and `type` of the `project` key of a Quarto configuration,
# read without a YAML parser: the keys on the first level under `project:`
quarto_project_fields <- function(lines) {
  lines <- sub("[[:space:]]+#.*$", "", lines)
  start <- grep("^project:[[:space:]]*$", lines)
  if (length(start) == 0) {
    return(list())
  }
  block <- lines[-seq_len(start[1])]
  end <- grep("^[^[:space:]]", block)
  if (length(end) > 0) {
    block <- block[seq_len(end[1] - 1)]
  }
  block <- block[grepl("[^[:space:]]", block)]
  if (length(block) == 0) {
    return(list())
  }
  indent <- sub("^([[:space:]]*).*$", "\\1", block[1])
  value_of <- function(key) {
    pattern <- paste0("^", indent, key, ":[[:space:]]*")
    hit <- grep(paste0(pattern, "[^[:space:]]"), block, value = TRUE)
    if (length(hit) == 0) {
      return(NULL)
    }
    value <- trimws(sub(pattern, "", hit[1]))
    gsub("^[\"']|[\"']$", "", value)
  }
  list(output_dir = value_of("output-dir"), type = value_of("type"))
}

# An absolute path with forward slashes and without "." or ".."
path_tidy_abs <- function(path) {
  fs::path_norm(fs::path_abs(path))
}

# Whether `path` is `parent` or inside it. Without case on Windows, where
# paths have none.
path_is_within <- function(path, parent) {
  p <- as.character(path_tidy_abs(path))
  q <- sub("/$", "", as.character(path_tidy_abs(parent)))
  if (.Platform$OS.type == "windows") {
    p <- tolower(p)
    q <- tolower(q)
  }
  p == q || startsWith(p, paste0(q, "/"))
}

# UTF-8 with a byte order mark, which spreadsheets need to show letters such
# as "\u00f8" right
write_hide_log_file <- function(rows, file, sep = ",") {
  con <- file(file, open = "w", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  cat("\ufeff", file = con)
  utils::write.table(
    rows,
    file = con,
    sep = sep,
    dec = if (sep == ";") "," else ".",
    row.names = FALSE,
    qmethod = "double",
    na = ""
  )
  invisible(file)
}

read_hide_log_file <- function(file) {
  header <- readLines(file, n = 1, warn = FALSE, encoding = "UTF-8")
  n_semicolons <- lengths(regmatches(header, gregexpr(";", header, fixed = TRUE)))
  n_commas <- lengths(regmatches(header, gregexpr(",", header, fixed = TRUE)))
  sep <- if (n_semicolons > n_commas) ";" else ","
  x <- utils::read.table(
    file,
    header = TRUE,
    sep = sep,
    quote = "\"",
    colClasses = "character",
    na.strings = "",
    fileEncoding = "UTF-8-BOM",
    check.names = FALSE,
    comment.char = "",
    stringsAsFactors = FALSE
  )
  for (col in intersect(c("threshold", "value"), names(x))) {
    x[[col]] <- as.numeric(sub(",", ".", x[[col]], fixed = TRUE))
  }
  x
}

#' Read the Hide Log
#'
#' Reads the log that `makeme(hide_log = )` writes, the questions that the
#' `hide_for_crowd_if_*` rules hid when the documents were rendered, into one
#' table, or the settings of those rules in each call. See the section *Hide
#' log* of [makeme()] for the columns.
#'
#' @param folder The folder of the log, as given to `hide_log`. Its CSV files
#'   are read, also those in subfolders.
#' @param what `"hidden"`, the default, for the questions that were hidden, or
#'   `"settings"` for the settings of the rules, such as the thresholds, in
#'   each call of `makeme()`.
#'
#' @return With `what = "hidden"`, a data frame with a row for each question
#'   and crowd that is hidden. With `what = "settings"`, a data frame with a
#'   row for each call, or one for several calls in a chunk with the same
#'   settings; all its columns are text. The columns of `hide_log_columns`
#'   come after the others, and are empty for the rows of documents that did
#'   not set them.
#'
#' @export
#'
#' @examples
#' log_folder <- tempfile("hide_log")
#' dir.create(log_folder)
#' read_hide_log(log_folder) # nothing logged yet
#' unlink(log_folder, recursive = TRUE)
read_hide_log <- function(folder, what = c("hidden", "settings")) {
  what <- rlang::arg_match(what)
  if (!rlang::is_string(folder)) {
    cli::cli_abort(
      "{.arg folder} must be a single string, not {.obj_type_friendly {folder}}."
    )
  }
  settings <- identical(what, "settings")
  empty <- data.frame(
    document = character(),
    chunk = character(),
    variable = character(),
    label = character(),
    mesos_var = character(),
    mesos_group = character(),
    crowd = character(),
    rule = character(),
    threshold = numeric(),
    value = numeric(),
    stringsAsFactors = FALSE
  )
  if (settings) {
    columns <- c(
      "document", "chunk", "type", "mesos_var", "mesos_group", "crowd",
      hide_log_setting_args()
    )
    empty <- as.data.frame(
      rlang::rep_named(columns, list(character())),
      stringsAsFactors = FALSE
    )
  }
  if (!dir.exists(folder)) {
    cli::cli_abort(
      c(
        "There is no folder {.path {folder}}.",
        "i" = "{.fn makeme} makes it when a document is rendered with {.arg hide_log} set."
      )
    )
  }
  files <- list.files(
    folder,
    pattern = "\\.csv$",
    recursive = TRUE,
    full.names = TRUE
  )
  files <- files[endsWith(files, hide_log_settings_ext) == settings]
  tables <- lapply(sort(files), read_hide_log_file)
  out <- do.call(vctrs::vec_rbind, c(list(empty), tables))
  rownames(out) <- NULL
  out
}
