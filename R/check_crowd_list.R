# Checks for the crowd helpers, which take a named list of outputs with one
# element per crowd (#650).

# Stops when `x` is one plot, table or Word chart where a list of them is
# expected. makeme() returns the output itself when it is asked for one
# crowd, so passing that on is an easy mistake. A data frame without columns
# is what makeme() returns when no crowd has anything to show, and passes:
# the helpers treat it as an empty list.
check_not_single_output <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  single <- if (ggplot2::is_ggplot(x)) {
    "a single ggplot"
  } else if (inherits(x, "ms_chart")) {
    "a single mschart object"
  } else if (is.data.frame(x) && ncol(x) > 0) {
    "a single data frame"
  } else {
    return(invisible(x))
  }
  cli::cli_abort(
    c(
      "{.arg {arg}} must be a named list with one element for each crowd, not {single}.",
      "i" = paste(
        "{.fn makeme} returns the output itself when it is asked for one crowd.",
        "Pass {.code simplify_output = FALSE} to {.fn makeme} to get a list,",
        "or put the output in a named list yourself, such as {.code list(Target = x)}."
      )
    ),
    call = call
  )
}

# Stops when an element of `x` has no name: the names become the tab labels,
# and an element without one could not be shown under a tab.
check_all_named <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (length(x) == 0) {
    return(invisible(x))
  }
  nms <- names(x)
  unnamed <- if (is.null(nms)) {
    seq_along(x)
  } else {
    which(is.na(nms) | !nzchar(nms))
  }
  if (length(unnamed) > 0) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must be a named list: the names become the tab labels.",
        "x" = "{cli::qty(length(unnamed))}Element{?s} {unnamed} {cli::qty(length(unnamed))}ha{?s/ve} no name."
      ),
      call = call
    )
  }
  invisible(x)
}

# Whether `x` is what makeme() returns when its hiding rules leave fewer than
# two crowds with something to show: the empty data frame of no crowd, or a
# named list with the plot of the one crowd that is left. The helpers that
# compare or lay out crowds then have nothing to do, and say nothing (#654).
fewer_than_two_crowds <- function(x) {
  if (is.data.frame(x)) {
    return(ncol(x) == 0)
  }
  is.list(x) &&
    length(x) == 1 &&
    !is.null(names(x)) &&
    !is.na(names(x)) &&
    nzchar(names(x)) &&
    ggplot2::is_ggplot(x[[1]])
}
