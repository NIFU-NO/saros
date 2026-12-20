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
  categories_treated_as_na = NULL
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

  for (d in dep) {
    # The thresholds of this variable: named, or else the unnamed (#662)
    valid_n_below <- threshold_for(hide_for_crowd_if_valid_n_below, d)
    category_k_below <- threshold_for(hide_for_crowd_if_category_k_below, d)
    category_n_below <- threshold_for(hide_for_crowd_if_category_n_below, d)
    cell_n_below <- threshold_for(hide_for_crowd_if_cell_n_below, d)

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

    if (keep_1 && keep_2 && keep_3 && keep_4 && keep_5 && keep_6) {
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
