keep_cols <- function(
  data,
  dep,
  indep = NULL,
  mesos_var = NULL,
  mesos_group = NULL,
  crowd = "all",
  hide_for_crowd_if_valid_n_below = 0, # 2
  hide_for_crowd_if_category_k_below = 0, # 3
  hide_for_crowd_if_category_n_below = 0, # 4
  hide_for_crowd_if_cell_n_below = 0, # 5
  hide_for_all_crowds_if_hidden_for_crowd_vars = NULL, # 6
  categories_treated_as_na = NULL,
  hide_for_crowd_if_valid_prop_below = 0, # 7
  hide_prop_numerator = "valid",
  hide_prop_denominator = "asked",
  hide_for_crowd_if_units_below = 0, # 8
  hide_for_crowd_if_unit_coverage_below = 0, # 9
  hide_coverage_unit_var = NULL,
  hide_coverage_units = NULL,
  hide_coverage_unit_min_n = 1,
  mesos_parent_var = NULL,
  parent_includes_target = FALSE,
  call = rlang::caller_env()
) {
  out <- data[
    makeme_keep_rows(
      data = data,
      crwd = crowd,
      mesos_var = mesos_var,
      mesos_group = mesos_group,
      mesos_parent_var = mesos_parent_var,
      parent_includes_target = parent_includes_target,
      call = call
    ),
    ,
    drop = FALSE
  ]

  kept_vars <- c()
  # Why each hidden variable is hidden: the first rule it fails, with the
  # threshold and the value observed, for the hide log (#665)
  hidden <- hidden_reasons()

  # The number who could have answered, for the share rule (#663). Worked
  # out only when the rule is on for a variable, so that a denominator set
  # for another report does not stop this one.
  prop_on <- any(vapply(
    dep,
    function(d) threshold_for(hide_for_crowd_if_valid_prop_below, d) > 0,
    logical(1)
  ))
  denominator <- if (prop_on) {
    prop_denominator(
      denominator = hide_prop_denominator,
      crowd_data = out,
      dep = dep,
      crowd = crowd,
      mesos_var = mesos_var,
      mesos_group = mesos_group,
      call = call
    )
  }

  # The number of units of the crowd, for the coverage rules (#664). The
  # rules are off in the reports of the units themselves, where mesos_var
  # is the unit.
  coverage_on <- any(vapply(
    dep,
    function(d) {
      threshold_for(hide_for_crowd_if_units_below, d) > 0 ||
        threshold_for(hide_for_crowd_if_unit_coverage_below, d) > 0
    },
    logical(1)
  )) &&
    !(rlang::is_string(hide_coverage_unit_var) &&
      identical(hide_coverage_unit_var, mesos_var))
  total_units <- NULL
  if (coverage_on) {
    if (!rlang::is_string(hide_coverage_unit_var)) {
      cli::cli_abort(
        c(
          "{.arg hide_coverage_unit_var} must name the column of the units, for {.arg hide_for_crowd_if_units_below} and {.arg hide_for_crowd_if_unit_coverage_below}.",
          "i" = "If a threshold is not in the call, it was set with {.fn global_settings_set}."
        ),
        call = call
      )
    }
    if (!hide_coverage_unit_var %in% names(data)) {
      cli::cli_abort(
        "{.arg hide_coverage_unit_var}: {.var {hide_coverage_unit_var}} is not a column of {.arg data}.",
        call = call
      )
    }
    total_units <- coverage_total(
      units = hide_coverage_units,
      unit_var = hide_coverage_unit_var,
      crowd_data = out,
      crowd = crowd,
      mesos_var = mesos_var,
      mesos_group = mesos_group,
      call = call
    )
  }

  for (d in dep) {
    # The thresholds of this variable: named, or else the unnamed (#662)
    valid_n_below <- threshold_for(hide_for_crowd_if_valid_n_below, d)
    category_k_below <- threshold_for(hide_for_crowd_if_category_k_below, d)
    category_n_below <- threshold_for(hide_for_crowd_if_category_n_below, d)
    cell_n_below <- threshold_for(hide_for_crowd_if_cell_n_below, d)
    valid_prop_below <- threshold_for(hide_for_crowd_if_valid_prop_below, d)
    units_below <- threshold_for(hide_for_crowd_if_units_below, d)
    unit_coverage_below <- threshold_for(hide_for_crowd_if_unit_coverage_below, d)

    d_char <- as.character(out[[d]])
    # The categories treated as NA are not valid answers, so the rules count
    # them as NA does: not in the valid N, not as categories used, not in
    # any cell (#655). Without this, a group with three valid answers and
    # five "Don't know" passed a threshold of 5.
    is_na_like <- is.na(d_char) | d_char %in% categories_treated_as_na
    valid <- out[[d]][!is_na_like]
    # A variable that is all NA has nothing to show, so it is always hidden;
    # `hide_for_crowd_if_all_na` is deprecated (#626). So has one whose
    # answers are all categories treated as NA.
    keep_1 <- !all(is_na_like)
    keep_2 <-
      sum(!is_na_like) >= valid_n_below
    x <- unique(d_char[!is_na_like])
    keep_3 <-
      length(x) >= category_k_below
    x <- table(valid, useNA = "no")
    x <- x[x > 0]
    keep_4 <-
      length(x) > 0 &&
      min(x, na.rm = TRUE) >= category_n_below

    keep_5 <- TRUE
    min_cell_n <- NA_real_
    if (length(indep) > 0) {
      # The smallest cell with something in it, over all indep; 0 when there
      # is no such cell
      min_cell_n <-
        lapply(indep, function(i) {
          x <- table(valid, out[[i]][!is_na_like], useNA = "no")
          x <- x[x > 0] # Only interested in cells with something in them
          if (length(x) > 0) min(x) else 0
        }) |>
        unlist() |>
        min()
      keep_5 <- min_cell_n > 0 && min_cell_n >= cell_n_below
    }

    keep_6 <- !d %in% hide_for_all_crowds_if_hidden_for_crowd_vars

    # The share who answered, compared as it is, without rounding (#663).
    # With nobody who could have answered there is no share; a variable
    # without answers is hidden by keep_1.
    keep_7 <- TRUE
    valid_prop <- NA_real_
    if (valid_prop_below > 0 && denominator > 0) {
      numerator <- if (identical(hide_prop_numerator, "all")) {
        sum(!is.na(d_char))
      } else {
        sum(!is_na_like)
      }
      valid_prop <- numerator / denominator
      keep_7 <- valid_prop >= valid_prop_below
    }

    # The units with enough valid answers, out of the units of the crowd,
    # also those without respondents (#664)
    keep_8 <- TRUE
    keep_9 <- TRUE
    units_with_answers <- NA_real_
    unit_coverage <- NA_real_
    if (coverage_on && (units_below > 0 || unit_coverage_below > 0)) {
      units <- out[[hide_coverage_unit_var]][!is_na_like]
      n_by_unit <- table(units, useNA = "no")
      units_with_answers <- sum(n_by_unit >= hide_coverage_unit_min_n)
      keep_8 <- units_with_answers >= units_below
      if (unit_coverage_below > 0 && total_units > 0) {
        unit_coverage <- units_with_answers / total_units
        keep_9 <- unit_coverage >= unit_coverage_below
      }
    }

    if (
      keep_1 && keep_2 && keep_3 && keep_4 && keep_5 && keep_6 && keep_7 &&
        keep_8 && keep_9
    ) {
      kept_vars <- c(kept_vars, d)
    } else {
      reason <- if (!keep_1) {
        hidden_reasons(d, "no_valid_answers", NA, 0)
      } else if (!keep_2) {
        hidden_reasons(
          d,
          "hide_for_crowd_if_valid_n_below",
          valid_n_below,
          sum(!is_na_like)
        )
      } else if (!keep_3) {
        hidden_reasons(
          d,
          "hide_for_crowd_if_category_k_below",
          category_k_below,
          length(unique(d_char[!is_na_like]))
        )
      } else if (!keep_4) {
        hidden_reasons(
          d,
          "hide_for_crowd_if_category_n_below",
          category_n_below,
          min(x)
        )
      } else if (!keep_5) {
        hidden_reasons(
          d,
          "hide_for_crowd_if_cell_n_below",
          cell_n_below,
          min_cell_n
        )
      } else if (!keep_7) {
        hidden_reasons(
          d,
          "hide_for_crowd_if_valid_prop_below",
          valid_prop_below,
          valid_prop
        )
      } else if (!keep_8) {
        hidden_reasons(
          d,
          "hide_for_crowd_if_units_below",
          units_below,
          units_with_answers
        )
      } else if (!keep_9) {
        hidden_reasons(
          d,
          "hide_for_crowd_if_unit_coverage_below",
          unit_coverage_below,
          unit_coverage
        )
      } else {
        hidden_reasons(d, "hide_for_all_crowds_if_hidden_for_crowd_vars", NA, NA)
      }
      hidden <- rbind(hidden, reason)
    }
  }

  list(
    data = out[, c(kept_vars, indep, mesos_var), drop = FALSE],
    kept_vars = kept_vars,
    omitted_vars = dep[!dep %in% kept_vars],
    hidden = hidden
  )
}

# Why variables are hidden, one row each: the rule (the name of the argument
# that sets it, or a name for a rule without one), its threshold for the
# variable and the value observed (#665). With no arguments, no rows.
hidden_reasons <- function(
  variable = character(),
  rule = character(),
  threshold = numeric(),
  value = numeric()
) {
  data.frame(
    variable = as.character(variable),
    rule = as.character(rule),
    threshold = as.numeric(threshold),
    value = as.numeric(value),
    stringsAsFactors = FALSE
  )
}

# The threshold of a hide rule for one variable: its own, when `thresholds`
# names it, else the unnamed value, else 0, which hides nothing (#662).
# makeme() adds its default as the unnamed value when none is given.
threshold_for <- function(thresholds, var) {
  nms <- names(thresholds)
  if (is.null(nms)) {
    return(thresholds[[1]])
  }
  if (var %in% nms) {
    return(unname(thresholds[[var]]))
  }
  unnamed <- thresholds[is.na(nms) | nms == ""]
  if (length(unnamed) > 0) {
    return(unname(unnamed[[1]]))
  }
  0
}

# The number who could have answered a variable, for
# `hide_for_crowd_if_valid_prop_below` (#663): the respondents of the crowd
# who answered any of `dep`, all its respondents, or the sizes of the groups
# from a data frame.
prop_denominator <- function(
  denominator,
  crowd_data,
  dep,
  crowd,
  mesos_var = NULL,
  mesos_group = NULL,
  call = rlang::caller_env()
) {
  if (identical(denominator, "respondents")) {
    return(nrow(crowd_data))
  }
  if (identical(denominator, "asked")) {
    answered <- !is.na(crowd_data[, dep, drop = FALSE])
    return(sum(rowSums(answered) > 0))
  }
  group_total(
    table = denominator,
    value_col = "size",
    what = "size",
    arg = "hide_prop_denominator",
    rule_args = "hide_for_crowd_if_valid_prop_below",
    crowd_data = crowd_data,
    crowd = crowd,
    mesos_var = mesos_var,
    mesos_group = mesos_group,
    call = call
  )
}

# The total of a crowd from a data frame with a value for each group of
# `mesos_var`: the target's group, the sum of the other groups for the
# others, the sum of all for "all". Without `mesos_var`, the sum of all.
# Every group of the crowd in the data, and the target, must have a value.
group_total <- function(
  table,
  value_col,
  what,
  arg,
  rule_args,
  crowd_data,
  crowd,
  mesos_var = NULL,
  mesos_group = NULL,
  call = rlang::caller_env()
) {
  values <- table[[value_col]]
  if (is.null(mesos_var)) {
    return(sum(values))
  }
  if (!mesos_var %in% names(table)) {
    cli::cli_abort(
      c(
        "{.arg {arg}} must have a column {.var {mesos_var}} with the groups of {.arg mesos_var}.",
        "i" = "Its columns are {.var {names(table)}}.",
        "i" = "If it is not in the call, it was set with {.fn global_settings_set}."
      ),
      call = call
    )
  }
  groups <- as.character(table[[mesos_var]])
  duplicated_groups <- unique(groups[duplicated(groups)])
  if (length(duplicated_groups) > 0) {
    cli::cli_abort(
      "{.arg {arg}} has more than one {what} for {.val {duplicated_groups}}.",
      call = call
    )
  }
  needed <- unique(as.character(crowd_data[[mesos_var]]))
  needed <- needed[!is.na(needed)]
  if (crowd == "target") {
    needed <- union(as.character(mesos_group), needed)
  }
  missing_groups <- setdiff(needed, groups)
  if (length(missing_groups) > 0) {
    cli::cli_abort(
      c(
        "{.arg {arg}} has no {what} for {cli::qty(missing_groups)} the group{?s} {.val {missing_groups}}.",
        "i" = "Add {cli::qty(missing_groups)}{?a row/rows} for {?it/them} to the data frame, or set {.arg {rule_args}} to 0."
      ),
      call = call
    )
  }
  in_target <- groups %in% as.character(mesos_group)
  switch(
    crowd,
    target = sum(values[in_target]),
    others = sum(values[!in_target]),
    # The groups of the parent that have respondents (#658)
    parent = sum(values[groups %in% needed]),
    sum(values)
  )
}

# The number of units of a crowd, for the coverage rules (#664): from the
# data frame of `hide_coverage_units`, or else the units among the crowd's
# respondents
coverage_total <- function(
  units,
  unit_var,
  crowd_data,
  crowd,
  mesos_var = NULL,
  mesos_group = NULL,
  call = rlang::caller_env()
) {
  if (is.null(units)) {
    unit_values <- crowd_data[[unit_var]]
    return(length(unique(unit_values[!is.na(unit_values)])))
  }
  group_total(
    table = units,
    value_col = "units",
    what = "number of units",
    arg = "hide_coverage_units",
    rule_args = c(
      "hide_for_crowd_if_units_below",
      "hide_for_crowd_if_unit_coverage_below"
    ),
    crowd_data = crowd_data,
    crowd = crowd,
    mesos_var = mesos_var,
    mesos_group = mesos_group,
    call = call
  )
}

# The rule of `hide_coverage_units`
is_coverage_units <- function(x) {
  is.null(x) ||
    (is.data.frame(x) &&
      ncol(x) >= 2 &&
      "units" %in% names(x) &&
      is.numeric(x$units) &&
      !anyNA(x$units) &&
      all(x$units >= 0))
}

# The rule of `hide_prop_denominator`
is_prop_denominator <- function(x) {
  if (rlang::is_string(x)) {
    return(x %in% c("asked", "respondents"))
  }
  is.data.frame(x) &&
    ncol(x) >= 2 &&
    "size" %in% names(x) &&
    is.numeric(x$size) &&
    !anyNA(x$size) &&
    all(x$size >= 0)
}
