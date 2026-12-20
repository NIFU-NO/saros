# Reading the defaults that a help page states, for comparison with the
# formals of the function (#648). The pages write them as
# `*default:* `<value>``, which roxygen2 turns into
# `\emph{default:} \code{<value>}` in the Rd file.

# The Rd of one help page: from the source tree under devtools, from the
# installed package under R CMD check, where man/ is not next to the tests.
read_help_page <- function(page) {
  source_file <- testthat::test_path("..", "..", "man", paste0(page, ".Rd"))
  if (file.exists(source_file)) {
    return(tools::parse_Rd(source_file))
  }
  tools::Rd_db("saros")[[paste0(page, ".Rd")]]
}

rd_flatten <- function(x) {
  if (is.character(x)) {
    return(paste(x, collapse = ""))
  }
  paste(vapply(x, rd_flatten, character(1)), collapse = "")
}

# One row per argument whose description states a default: the argument, and
# the default as the page writes it. An `\item` for several arguments gives a
# row for each.
documented_defaults <- function(rd) {
  tags <- vapply(rd, function(x) rlang::`%||%`(attr(x, "Rd_tag"), ""), character(1))
  if (!any(tags == "\\arguments")) {
    return(NULL)
  }
  arguments <- rd[[which(tags == "\\arguments")]]
  rows <- list()
  for (item in arguments) {
    if (!identical(attr(item, "Rd_tag"), "\\item")) next
    argument_names <- trimws(strsplit(rd_flatten(item[[1]]), ",")[[1]])
    text <- gsub("[[:space:]]+", " ", rd_flatten(item[[2]]))
    default <- regmatches(
      text,
      regexec("default:\\s*(.*?)\\s*(\\(optional\\)|$)", text)
    )[[1]]
    if (length(default) == 0) next
    # The value ends where the description goes on: at the first space that
    # is not inside quotes or brackets.
    value <- documented_value(default[2])
    rows[[length(rows) + 1]] <- data.frame(
      argument = argument_names,
      documented = value
    )
  }
  do.call(rbind, rows)
}

# The value ends at the first space, or the first closing bracket without its
# opening one, that is not inside quotes or brackets. The second covers pages
# that write `(default: "N = ")`.
documented_value <- function(text) {
  chars <- strsplit(text, "", fixed = TRUE)[[1]]
  depth <- 0L
  quote <- ""
  for (i in seq_along(chars)) {
    ch <- chars[i]
    if (nzchar(quote)) {
      if (ch == quote) quote <- ""
    } else if (ch %in% c("\"", "'")) {
      quote <- ch
    } else if (ch %in% c("(", "[", "{")) {
      depth <- depth + 1L
    } else if (ch %in% c(")", "]", "}")) {
      depth <- depth - 1L
      if (depth < 0L) {
        return(paste(chars[seq_len(i - 1)], collapse = ""))
      }
    } else if (ch == " " && depth == 0L) {
      return(paste(chars[seq_len(i - 1)], collapse = ""))
    }
  }
  text
}

# Every help page of a function in the namespace whose arguments state a
# default, with the function. Pages for data sets and for several functions
# that are not one of them are left out.
pages_with_defaults <- function() {
  ns <- asNamespace("saros")
  source_dir <- testthat::test_path("..", "..", "man")
  pages <- if (dir.exists(source_dir)) {
    sub("[.]Rd$", "", list.files(source_dir, pattern = "[.]Rd$"))
  } else {
    sub("[.]Rd$", "", names(tools::Rd_db("saros")))
  }
  pages[vapply(
    pages,
    function(page) {
      exists(page, envir = ns, inherits = FALSE) &&
        is.function(get(page, envir = ns)) &&
        !is.null(documented_defaults(read_help_page(page)))
    },
    logical(1)
  )]
}

same_value <- function(documented, actual) {
  if (is.numeric(documented) && is.numeric(actual)) {
    return(
      length(documented) == length(actual) &&
        isTRUE(all.equal(as.double(documented), as.double(actual)))
    )
  }
  identical(documented, actual)
}

# Whether a stated default is the default in the formals. A character vector
# of several values is either a vector default or the choices of an argument
# matched with match.arg() or rlang::arg_match(), whose default is the first
# choice. A page may state either: the whole vector, or its first element.
same_default <- function(documented, formal) {
  same_value(documented, formal) ||
    (is.character(formal) &&
      length(formal) > 1 &&
      same_value(documented, formal[1]))
}

# The documented defaults of a page next to the defaults in the formals.
compare_documented_defaults <- function(fun, page) {
  docs <- documented_defaults(read_help_page(page))
  # A page can describe an argument that this function does not have, such
  # as a page shared by a generic and its methods
  docs <- docs[docs$argument %in% names(formals(fun)), , drop = FALSE]
  docs$actual <- rep(NA_character_, nrow(docs))
  docs$same <- rep(NA, nrow(docs))
  for (i in seq_len(nrow(docs))) {
    documented <- eval(str2lang(docs$documented[i]), envir = baseenv())
    formal <- eval(formals(fun)[[docs$argument[i]]], envir = environment(fun))
    docs$actual[i] <- paste(deparse(formal), collapse = "")
    docs$same[i] <- same_default(documented, formal)
  }
  docs
}
