# Helper function to extract main question from the data. Several questions are
# joined with `collapse`; `NULL` returns each of them.
get_main_question <-
  function(
    x,
    label_separator,
    warn_multiple = TRUE,
    collapse = "\n",
    call = rlang::caller_env()
  ) {
    x <- x[!is.na(x)]
    if (length(x) == 0) {
      return("")
    }
    if (!rlang::is_string(label_separator) && length(x) == 1) {
      return(x)
    }

    if (!(is.character(x) || is.factor(x) || is.ordered(x))) {
      cli::cli_abort(
        c(
          x = "{.arg x} must be of type {.cls character} or {.cls factor}.",
          i = "not {.obj_type_friendly {x}}."
        ),
        call = call
      )
    }

    x <-
      stringi::stri_replace(
        str = x,
        regex = stringi::stri_c(
          ignore_null = TRUE,
          "^(.*)",
          label_separator,
          "(.*)$"
        ),
        replacement = "$1",
        dot_all = TRUE
      ) |>
      unique()
    if (length(x) > 1L && isTRUE(warn_multiple) && !is.null(label_separator)) {
      cli::cli_warn(
        c(
          x = "There are multiple main questions for these variables.",
          i = "Check your data."
        ),
        call = call
      )
    }
    if (is.null(collapse)) {
      return(as.character(x))
    }
    stringi::stri_c(ignore_null = TRUE, x, collapse = collapse)
  }
