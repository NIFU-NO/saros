# The arguments of keep_cols() that do not depend on the crowd: the rules and
# what they need
keep_cols_args <- function(args) {
  # A list with NULL elements kept, as the arguments of keep_cols()
  list(
    indep = args$indep,
    mesos_var = args$mesos_var,
    hide_for_crowd_if_valid_n_below = args$hide_for_crowd_if_valid_n_below,
    hide_for_crowd_if_category_k_below = args$hide_for_crowd_if_category_k_below,
    hide_for_crowd_if_category_n_below = args$hide_for_crowd_if_category_n_below,
    hide_for_crowd_if_cell_n_below = args$hide_for_crowd_if_cell_n_below,
    hide_for_crowd_if_indep_n_below = args$hide_for_crowd_if_indep_n_below,
    hide_for_crowd_if_other_answers_n_below = args$hide_for_crowd_if_other_answers_n_below,
    categories_treated_as_na = args$categories_treated_as_na,
    hide_for_crowd_if_valid_prop_below = args$hide_for_crowd_if_valid_prop_below,
    hide_prop_numerator = args$hide_prop_numerator,
    hide_prop_denominator = args$hide_prop_denominator,
    hide_for_crowd_if_units_below = args$hide_for_crowd_if_units_below,
    hide_for_crowd_if_unit_coverage_below = args$hide_for_crowd_if_unit_coverage_below,
    hide_coverage_unit_var = args$hide_coverage_unit_var,
    hide_coverage_units = args$hide_coverage_units,
    hide_coverage_unit_min_n = args$hide_coverage_unit_min_n,
    mesos_parent_var = args$mesos_parent_var,
    parent_includes_target = args$parent_includes_target,
    # These types list the values one by one, numeric ones too (#516)
    numeric_as_categories = any(
      args[["type"]] %in% c("chr_table_html", "chr_table_docx")
    ),
    count_missing_indep = shows_missing_indep(args)
  )
}

#' Questions to Hide Against Subtraction
#'
#' Internal helper for `makeme(hide_against_subtraction = )` (#779). When the
#' hide rules hide a question for one group of `mesos_var`, the reports of
#' the other groups can give its result away: everyone minus the groups that
#' are shown is the groups that are hidden. This works out, from the data of
#' all the groups, what the report of each group hides, and what must be
#' hidden in addition. Every report comes to the same answer, as long as they
#' have the same data and settings.
#'
#' @details
#' The hidden groups together are a group whose result is known, so they must
#' pass the rules that protect respondents, as any group must. The rules on
#' how many of those asked have answered are not among them. A group without
#' valid answers has nothing to protect.
#'
#' With `mesos_parent_var`, the reports also show the result of the parent,
#' so the same goes for the hidden groups of each parent. The total of a
#' parent whose groups are all hidden is not shown, and such parents are
#' together what is left of everyone.
#'
#' @param args List of makeme function arguments.
#' @param call The call to name in an error.
#'
#' @return A list named by crowd, with the questions to hide for it.
#'
#' @keywords internal
subtraction_vars <- function(args, call = rlang::caller_env()) {
  how <- args[["hide_against_subtraction"]] %||% "no"
  if (identical(how, "no") || !rlang::is_string(args$mesos_var)) {
    return(list())
  }
  rules <- keep_cols_args(args)
  has_parent <- rlang::is_string(args$mesos_parent_var) &&
    args$mesos_parent_var %in% names(args$data)
  data <- as.data.frame(args$data)[unique(c(
    args$dep,
    args$indep,
    args$mesos_var,
    if (has_parent) args$mesos_parent_var,
    intersect(args$hide_coverage_unit_var, names(args$data))
  ))]
  rows <- split(seq_len(nrow(data)), as.character(data[[args$mesos_var]]))
  # The same order in every session, for groups of the same size
  rows <- rows[order(names(rows), method = "radix")]

  # What each group's own report hides, and its number of valid answers
  hidden <- valid_n <- matrix(
    0,
    nrow = length(rows),
    ncol = length(args$dep),
    dimnames = list(names(rows), args$dep)
  )
  for (group in names(rows)) {
    group_data <- data[rows[[group]], , drop = FALSE]
    omitted <- rlang::exec(
      keep_cols,
      data = group_data,
      dep = args$dep,
      crowd = "target",
      mesos_group = group,
      !!!rules,
      call = call
    )$omitted_vars
    hidden[group, ] <- args$dep %in% omitted
    valid_n[group, ] <- vapply(
      args$dep,
      function(d) {
        answers <- as.character(group_data[[d]])
        sum(!is.na(answers) & !answers %in% args$categories_treated_as_na)
      },
      numeric(1)
    )
  }
  # One parent for each group; a group without one is a parent of its own
  parents <- if (has_parent) {
    vapply(
      names(rows),
      function(group) {
        x <- as.character(data[[args$mesos_parent_var]][rows[[group]]])
        c(x[!is.na(x)], paste0("\r", group))[1]
      },
      character(1)
    )
  }

  # The rules that protect respondents, for some groups together
  rules[c(
    "hide_for_crowd_if_valid_prop_below",
    "hide_for_crowd_if_units_below",
    "hide_for_crowd_if_unit_coverage_below"
  )] <- 0
  is_safe <- function(d, groups) {
    length(rlang::exec(
      keep_cols,
      data = data[unlist(rows[groups]), , drop = FALSE],
      dep = d,
      crowd = "all",
      !!!rules,
      call = call
    )$omitted_vars) == 0
  }

  in_addition <- lapply(rlang::set_names(args$dep), function(d) {
    answered <- valid_n[, d] > 0
    groups_to_hide(
      n = valid_n[answered, d],
      hidden = hidden[answered, d] == 1,
      parents = parents[answered],
      is_safe = function(groups) is_safe(d, groups)
    )
  })

  if (identical(how, "next_group")) {
    here <- vapply(in_addition, function(x) args$mesos_group %in% x, logical(1))
    return(list(target = args$dep[here]))
  }
  found <- args$dep[lengths(in_addition) > 0]
  list(others = found, parent = found, all = found)
}

#' Groups to Hide Next to Those Already Hidden
#'
#' Internal helper of [subtraction_vars()] (#779), for one question.
#'
#' @param n Number of valid answers, named by group. Every group has some.
#' @param hidden Logical, whether the report of each group hides the question.
#' @param parents The parent of each group, or `NULL` without parents.
#' @param is_safe Function of the names of some groups: whether their result
#'   together may be known.
#'
#' @return The names of the groups to hide in addition: the smallest ones, one
#'   at a time until the hidden groups are safe together.
#'
#' @keywords internal
groups_to_hide <- function(n, hidden, parents = NULL, is_safe) {
  groups <- names(n)
  before <- hidden
  smallest <- function(which) groups[which][which.min(n[which])]
  repeat {
    if (!any(hidden) || all(hidden)) {
      break
    }
    hide <- character()
    left <- hidden
    for (parent in unique(parents[hidden])) {
      in_parent <- parents == parent
      if (all(hidden[in_parent])) {
        next
      }
      left <- left & !in_parent
      if (!is_safe(groups[in_parent & hidden])) {
        hide <- c(hide, smallest(in_parent & !hidden))
      }
    }
    if (length(hide) == 0 && any(left) && !is_safe(groups[left])) {
      if (is.null(parents)) {
        hide <- smallest(!hidden)
      } else {
        # The total of a parent is shown until all its groups are hidden
        size <- tapply(n, parents, sum)
        shown <- unique(parents[!hidden])
        shown <- shown[order(size[shown], shown, method = "radix")]
        hide <- groups[parents == shown[1] & !hidden]
      }
    }
    if (length(hide) == 0) {
      break
    }
    hidden[groups %in% hide] <- TRUE
  }
  groups[hidden & !before]
}

# The questions that a crowd leaves out only because of
# `hide_against_subtraction`, its own or that of a crowd it follows, for
# hidden_note() (#779)
hidden_by_subtraction <- function(crowd_filtering, args) {
  hidden_list <- crowd_filtering$hidden_list
  crowds <- unique(args$crowd)
  lapply(rlang::set_names(crowds), function(crwd) {
    linked <- c(crwd, linked_crowds(crwd, args, names(hidden_list)))
    rows <- do.call(rbind, unname(hidden_list[intersect(linked, names(hidden_list))]))
    by_rule <- rows$rule == "hide_against_subtraction"
    setdiff(rows$variable[by_rule], rows$variable[!by_rule])
  })
}
