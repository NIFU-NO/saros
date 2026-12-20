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
    if (length(indep) > 0) {
      keep_5 <-
        lapply(indep, function(i) {
          x <- table(valid, out[[i]][!is_na_like], useNA = "no")
          x <- x[x > 0] # Only interested in cells with something in them
          length(x) > 0 &&
            min(x, na.rm = TRUE) >= cell_n_below
        }) |>
        unlist() |>
        all()
    }

    keep_6 <- !d %in% hide_for_all_crowds_if_hidden_for_crowd_vars

    if (keep_1 && keep_2 && keep_3 && keep_4 && keep_5 && keep_6) {
      kept_vars <- c(kept_vars, d)
    }
  }

  list(
    data = out[, c(kept_vars, indep, mesos_var), drop = FALSE],
    kept_vars = kept_vars,
    omitted_vars = dep[!dep %in% kept_vars]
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
