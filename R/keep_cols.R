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
  call = rlang::caller_env()
) {
  out <- data[
    makeme_keep_rows(
      data = data,
      crwd = crowd,
      mesos_var = mesos_var,
      mesos_group = mesos_group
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

  for (d in dep) {
    # The thresholds of this variable: named, or else the unnamed (#662)
    valid_n_below <- threshold_for(hide_for_crowd_if_valid_n_below, d)
    category_k_below <- threshold_for(hide_for_crowd_if_category_k_below, d)
    category_n_below <- threshold_for(hide_for_crowd_if_category_n_below, d)
    cell_n_below <- threshold_for(hide_for_crowd_if_cell_n_below, d)
    valid_prop_below <- threshold_for(hide_for_crowd_if_valid_prop_below, d)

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

    if (keep_1 && keep_2 && keep_3 && keep_4 && keep_5 && keep_6 && keep_7) {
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

  sizes <- denominator
  if (is.null(mesos_var)) {
    return(sum(sizes$size))
  }
  if (!mesos_var %in% names(sizes)) {
    cli::cli_abort(
      c(
        "{.arg hide_prop_denominator} must have a column {.var {mesos_var}} with the groups of {.arg mesos_var}.",
        "i" = "Its columns are {.var {names(sizes)}}.",
        "i" = "If it is not in the call, it was set with {.fn global_settings_set}."
      ),
      call = call
    )
  }
  groups <- as.character(sizes[[mesos_var]])
  duplicated_groups <- unique(groups[duplicated(groups)])
  if (length(duplicated_groups) > 0) {
    cli::cli_abort(
      "{.arg hide_prop_denominator} has more than one size for {.val {duplicated_groups}}.",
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
        "{.arg hide_prop_denominator} has no size for {cli::qty(missing_groups)} the group{?s} {.val {missing_groups}}.",
        "i" = "Add {cli::qty(missing_groups)}{?a row/rows} with {?its size/their sizes} to the data frame, or set {.arg hide_for_crowd_if_valid_prop_below} to 0."
      ),
      call = call
    )
  }
  in_target <- groups %in% as.character(mesos_group)
  switch(
    crowd,
    target = sum(sizes$size[in_target]),
    others = sum(sizes$size[!in_target]),
    sum(sizes$size)
  )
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
