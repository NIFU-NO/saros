#' Note for the Reader About Hidden Questions
#'
#' @description
#' The `hide_for_crowd_if_*` rules of [makeme()] leave out questions that too
#' few have answered, or whose answers vary too little. A report then shows a
#' caption with nothing under it, or a figure that lacks some of its
#' questions. `hidden_note()` gives the text that tells the reader why.
#'
#' It needs a result of `makeme(record_hidden = TRUE)`, which records the
#' questions not shown for each crowd.
#'
#' @param x A result of `makeme(record_hidden = TRUE)`.
#' @param crowd *Which crowd to write about*
#'
#'   `scalar<character>` // *default:* `NULL` (`optional`)
#'
#'   A crowd that the call of [makeme()] asked for: `"target"`, `"others"` or
#'   `"all"`, or its name as in the output, such as `"Target"`. With `NULL`,
#'   the note is about the questions that no crowd of the call shows.
#'
#' @return A string:
#'   - `translations$hidden_note` when none of the questions is shown;
#'   - `translations$hidden_note_some_prefix`, the labels of the questions not
#'     shown, and `translations$hidden_note_some_suffix`, when some are shown
#'     and some are not;
#'   - `""` when every question is shown.
#'
#'   Questions that only `hide_against_subtraction` hides have their own texts,
#'   `translations$hidden_note_subtraction` and
#'   `translations$hidden_note_subtraction_some_prefix`. With questions of both
#'   kinds, the note has a sentence for each.
#'
#'   The texts are those in effect for the call of [makeme()], from its
#'   `translations` or from [global_settings_set()]. A label is given as the
#'   output shows it: the part after `label_separator`. The note never states
#'   a number of answers.
#'
#' @export
#' @examples
#' d <- ex_survey
#' d$b_1[d$f_uni == "Uni of A"] <- NA
#' out <- makeme(
#'   data = d, dep = b_1:b_3, type = "cat_table_html",
#'   crowd = c("target", "others"), mesos_var = "f_uni",
#'   mesos_group = "Uni of A", record_hidden = TRUE
#' )
#' names(out)
#' hidden_note(out)
#' hidden_note(out, crowd = "target")
#'
#' # Nothing shown for the target or the others
#' none <- makeme(
#'   data = ex_survey, dep = b_1:b_3, type = "cat_table_html",
#'   crowd = c("target", "others"), mesos_var = "f_uni",
#'   mesos_group = "Uni of A", hide_for_crowd_if_valid_n_below = 1000,
#'   record_hidden = TRUE
#' )
#' hidden_note(none)
hidden_note <- function(x, crowd = NULL) {
  record <- attr(x, "saros_hidden", exact = TRUE)
  if (is.null(record)) {
    cli::cli_abort(c(
      "{.arg x} has no record of the questions that are hidden.",
      "i" = "Make it with {.code makeme(record_hidden = TRUE)}."
    ))
  }
  ids <- names(record$crowd)
  if (!is.null(crowd)) {
    if (!rlang::is_string(crowd) || !crowd %in% c(ids, record$crowd)) {
      cli::cli_abort(c(
        "{.arg crowd} must be one of the crowds that {.fn makeme} was asked for.",
        "i" = "These are {.val {unique(c(ids, unname(record$crowd)))}}.",
        "x" = "You supplied {.val {crowd}}."
      ))
    }
    ids <- ids[ids == crowd | record$crowd == crowd][1]
  }
  hidden <- Reduce(intersect, record$hidden[ids])
  hidden <- record$dep[record$dep %in% hidden]
  if (length(hidden) == 0) {
    return("")
  }
  # Hidden to protect another group in one of the crowds, and for no other
  # reason in any of them (#779)
  other_reason <- unlist(lapply(ids, function(id) {
    setdiff(record$hidden[[id]], record$subtraction[[id]])
  }))
  subtraction <- setdiff(hidden, other_reason)
  too_few <- setdiff(hidden, subtraction)
  if (length(hidden) == length(record$dep)) {
    if (length(subtraction) == 0) {
      return(record$note)
    }
    if (length(too_few) == 0) {
      return(record$note_subtraction)
    }
  }
  some <- function(prefix, vars) {
    if (length(vars) > 0) {
      paste0(
        prefix,
        paste(record$label[vars], collapse = ", "),
        record$note_some_suffix
      )
    }
  }
  paste(
    c(
      some(record$note_some_prefix, too_few),
      some(record$note_subtraction_some_prefix, subtraction)
    ),
    collapse = " "
  )
}
