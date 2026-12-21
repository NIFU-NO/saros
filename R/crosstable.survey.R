# Survey designs and the rows outside their domain
#
# srvyr::filter() drops the rows of most designs, but keeps those of a
# calibrated or PPS design, with a probability of Inf (a weight of 0): see
# `[.survey.design2`. Such a row is outside the domain. It is not a
# respondent, and its values must not decide whether NA is shown, nor make
# empty groups and categories (#685).
survey_in_domain <- function(data) {
  prob <- data$prob
  if (is.null(prob)) {
    return(rep(TRUE, nrow(data$variables)))
  }
  is.finite(prob)
}

# A variable of a design, for the rows in its domain
survey_pull <- function(data, var) {
  data$variables[[var]][survey_in_domain(data)]
}

# The median with weights: the smallest value at which the cumulative share
# of the weights reaches one half, or the mean of it and the next value when
# the share is exactly one half. With equal weights it is stats::median().
# srvyr::survey_median() took the lower of the two middle values, and stops
# on a group with a single answer under the rule that does not (#685).
weighted_median <- function(x, w) {
  keep <- !is.na(x) & !is.na(w) & w > 0
  x <- x[keep]
  w <- w[keep]
  if (length(x) == 0) {
    return(NA_real_)
  }
  o <- order(x)
  x <- x[o]
  share <- cumsum(w[o]) / sum(w)
  tol <- sqrt(.Machine$double.eps)
  i <- which(share >= 0.5 - tol)[1]
  if (abs(share[i] - 0.5) < tol && i < length(x)) {
    return((x[i] + x[i + 1]) / 2)
  }
  x[i]
}

# Helper function: Prepare data for processing for tbl_svy
crosstable_prepare_data_svy <- function(
  data,
  dep_var,
  indep,
  showNA,
  categories_treated_as_na = NULL
) {
  out <- srvyr::rename(data, .category = tidyselect::all_of(dep_var))
  col <- survey_pull(out, ".category")

  if (!is.factor(col) && dplyr::n_distinct(col, na.rm = FALSE) <= 10) {
    out <- srvyr::mutate(out, .category = factor(.data$.category))
    col <- survey_pull(out, ".category")
  }

  # The value of each answer for the mean and median, before a missing
  # answer becomes the level "NA": see crosstable_prepare_data() (#680)
  out <- srvyr::mutate(out, .saros_value = crosstable_value(.data$.category))
  # The categories treated as NA have no value either (#655)
  out <- srvyr::mutate(
    out,
    .saros_value = dplyr::if_else(
      as.character(.data$.category) %in% .env$categories_treated_as_na,
      NA_real_,
      .data$.saros_value
    )
  )

  if (showNA == "always" || (showNA == "ifany" && anyNA(col))) {
    out <- srvyr::mutate(
      out,
      .category = forcats::fct_na_value_to_level(
        f = .data$.category,
        level = "NA"
      )
    )
  } else {
    out <- srvyr::filter(out, !is.na(.data$.category))
  }
  # Shown, or dropped, as NA is (#655)
  if (showNA == "never") {
    out <- srvyr::filter(
      out,
      !as.character(.data$.category) %in% .env$categories_treated_as_na
    )
  }

  for (indep_var in indep) {
    indep_col <- survey_pull(out, indep_var)
    if (showNA == "always" || (showNA == "ifany" && anyNA(indep_col))) {
      out <- srvyr::mutate(
        out,
        srvyr::across(
          .cols = tidyselect::all_of(indep_var),
          .fns = ~ forcats::fct_na_value_to_level(f = .x, level = "NA")
        )
      )
    } else {
      out <- srvyr::filter(
        out,
        dplyr::if_all(
          .cols = tidyselect::all_of(indep_var),
          .fns = ~ !is.na(.x)
        )
      )
    }
  }
  # The weight of each row, 0 outside the domain, for the median. Taken here:
  # within a group of srvyr::summarize(), cur_svy_wts() gives the weights of
  # every row of the design (srvyr 1.3.1).
  srvyr::mutate(out, .saros_weight = srvyr::cur_svy_wts())
}

# Helper function: Calculate mean values for tbl_svy
crosstable_calculate_means_svy <- function(data, indep) {
  summary_mean <- srvyr::group_by(
    data,
    srvyr::across(tidyselect::all_of(indep))
  )
  summary_mean <- srvyr::summarize(
    summary_mean,
    # INTENTIONAL: see the note in crosstable_calculate_means() — the mean is
    # taken over ordinal factor level codes, not over the label text (#577).
    .mean = srvyr::survey_mean(
      .data$.saros_value,
      na.rm = TRUE
    )
  )
  summary_mean <- srvyr::ungroup(summary_mean)
  # Only the mean and its standard error, joined to the proportions by the
  # independent variables. The counts that were also here, one of them an
  # NA placeholder, were joined on as well, matched nothing, and left every
  # mean NA (#685).
  as.data.frame(summary_mean)[, c(indep, ".mean", ".mean_se"), drop = FALSE]
}


# Helper function: Calculate median values for tbl_svy
crosstable_calculate_medians_svy <- function(data, indep) {
  summary_median <- srvyr::group_by(
    data,
    srvyr::across(tidyselect::all_of(indep))
  )
  summary_median <- srvyr::summarize(
    summary_median,
    # INTENTIONAL: see the note in crosstable_calculate_means() — the median
    # is taken over ordinal factor level codes, not over the label text (#577).
    .median = srvyr::unweighted(
      weighted_median(.data$.saros_value, .data$.saros_weight)
    )
  )
  summary_median <- srvyr::ungroup(summary_median)
  # Only the median, as for data frames: see crosstable_calculate_means_svy()
  as.data.frame(summary_median)[, c(indep, ".median"), drop = FALSE]
}

# Helper function: Calculate proportions for tbl_svy
#
# The count of each category is weighted, as the proportion is: it is the
# estimate behind the bar. The N, `.count_per_dep` and
# `.count_per_indep_group`, is the number of respondents, as the hide rules
# count it, and so is `.count_respondents`, the respondents in each cell, for
# the N in labels and tooltips. Until #685 the N were sums of weights.
crosstable_calculate_proportions_svy <- function(
  data,
  dep_var,
  fct_lvls,
  indep
) {
  summary_prop <- srvyr::group_by(
    data,
    srvyr::across(tidyselect::all_of(c(indep, ".category")))
  )

  # Calculate total counts and proportions. survey_prop() with
  # `proportion = FALSE`: the model of `TRUE`, which srvyr 1.3 made the
  # default, warned on the rows outside the domain. Only its confidence
  # interval differs, which is not used.
  summary_prop <- srvyr::summarize(
    summary_prop,
    .count = srvyr::survey_total(na.rm = TRUE),
    .proportion = srvyr::survey_prop(proportion = FALSE),
    .count_respondents = srvyr::unweighted(dplyr::n())
  )
  summary_prop <- as.data.frame(srvyr::ungroup(summary_prop))
  # A cell with no respondent is a group or category met only outside the
  # domain
  summary_prop <- summary_prop[
    summary_prop$.count_respondents > 0,
    ,
    drop = FALSE
  ]

  # Summaries per dep variable (e.g. b_1, b_2): the respondents behind it
  summary_prop$.count_per_dep <- sum(summary_prop$.count_respondents)

  # Summaries per indep group (e.g. males, females): its respondents
  summary_prop$.count_per_indep_group <- if (length(indep) > 0) {
    stats::ave(
      summary_prop$.count_respondents,
      summary_prop[, indep, drop = FALSE],
      FUN = sum
    )
  } else {
    summary_prop$.count_per_dep
  }
  # The other standard errors are left to new_saros_summary(), which fills
  # them with NA (#714)

  summary_prop$.category <- factor(
    x = summary_prop$.category,
    levels = fct_lvls,
    labels = fct_lvls,
    exclude = character()
  )

  summary_prop
}


# Helper function: Process a single dependent variable for tbl_svy
crosstable_process_dep_svy <- function(
  data,
  dep_var,
  indep,
  showNA,
  translations,
  call,
  categories_treated_as_na = NULL
) {
  out <- crosstable_prepare_data_svy(
    data,
    dep_var,
    indep,
    showNA,
    categories_treated_as_na = categories_treated_as_na
  )
  if (!any(survey_in_domain(out))) {
    empty <- crosstable_empty_output(
      dep_var,
      indep,
      data = survey_variables(data)
    )
    empty$.count_respondents <- NA_integer_
    return(empty)
  }
  col <- survey_pull(out, ".category")
  # The levels of the variable itself, as for data frames (see
  # crosstable_process_dep()): a missing answer is then NA in the output, not
  # the level "NA", which the figures took for a category of its own (#685)
  dep_col <- survey_variables(data)[[dep_var]]
  fct_lvls <- if (is.factor(dep_col)) {
    levels(dep_col)
  } else if (is.factor(col)) {
    levels(col)
  } else {
    sort(unique(col))
  }
  # Dropped with showNA = "never", as NA is (#655)
  if (showNA == "never") {
    fct_lvls <- setdiff(fct_lvls, categories_treated_as_na)
  }

  summary_mean <- crosstable_calculate_means_svy(data = out, indep = indep)
  summary_median <- crosstable_calculate_medians_svy(data = out, indep = indep)
  summary_prop <- crosstable_calculate_proportions_svy(
    data = out,
    dep_var = dep_var,
    fct_lvls = fct_lvls,
    indep = indep
  )

  merged_output <- crosstable_merge_summaries(
    summary_prop = summary_prop,
    summary_mean = summary_mean,
    summary_median = summary_median,
    indep = indep
  )
  crosstable_finalize_variable_output(
    merged_output,
    dep_var,
    survey_variables(data)
  )
}


# Helper function: Add the total group for tbl_svy
#
# For data frames the rows are copied into the total group,
# crosstable_add_totals(), which a survey design does not allow. Here the
# total group is estimated without the independent variable and added to the
# rows of each group, under the name `translations$by_total`. Until #685,
# `totals` was ignored for survey data.
crosstable_add_totals_svy <- function(
  out,
  data,
  dep_var,
  indep,
  showNA,
  translations,
  call,
  categories_treated_as_na = NULL
) {
  for (indep_var in indep) {
    total <- crosstable_process_dep_svy(
      data,
      dep_var,
      setdiff(indep, indep_var),
      showNA,
      translations,
      call,
      categories_treated_as_na = categories_treated_as_na
    )
    if (nrow(total) == 0 || all(is.na(total$.count))) {
      next
    }
    # The respondents behind the variable, as in the groups: for data frames
    # the copies in the total group are not counted again (#625)
    total$.count_per_dep <- out$.count_per_dep[1]
    groups <- out[[indep_var]]
    lvls <- c(
      if (is.factor(groups)) levels(groups) else unique(as.character(groups)),
      translations$by_total
    )
    out[[indep_var]] <- factor(
      as.character(groups),
      levels = lvls,
      ordered = is.ordered(groups),
      exclude = NULL
    )
    total[[indep_var]] <- factor(
      rep(translations$by_total, nrow(total)),
      levels = lvls,
      ordered = is.ordered(groups)
    )
    out <- dplyr::bind_rows(out, total[, names(out)])
  }
  out
}


#' @export
crosstable.tbl_svy <- function(
  data,
  dep = colnames(data),
  indep = NULL,
  showNA = eval(formals(makeme)$showNA),
  totals = eval(formals(makeme)$totals),
  translations = eval(formals(makeme)$translations),
  categories_treated_as_na = NULL,
  ...,
  call = rlang::caller_env()
) {
  # Validate inputs
  if (
    inherits(data, "tbl_svy") &&
      !requireNamespace("srvyr", quietly = TRUE)
  ) {
    cli::cli_abort(
      "Needs {.pkg srvyr} to use tbl_svy objects: {.run install.packages('srvyr')}."
    )
  }

  showNA <- rlang::arg_match(
    showNA,
    values = eval(formals(makeme)$showNA),
    error_call = call
  )

  crosstable_validate_columns(
    data = survey_variables(data),
    dep = dep,
    indep = indep
  )

  # Prepare dependent and independent variable labels
  indep_labels <- get_raw_labels(data = survey_variables(data), col_pos = indep)
  dep_cols <- setdiff(dep, indep)
  if (length(dep_cols) == 0) {
    return()
  }

  # Generate crosstables for each dependent variable
  output <- lapply(stats::setNames(dep_cols, dep_cols), function(dep_var) {
    out <- crosstable_process_dep_svy(
      data,
      dep_var,
      indep,
      showNA,
      translations,
      call,
      categories_treated_as_na = categories_treated_as_na
    )
    if (length(indep) > 0 && isTRUE(totals)) {
      out <- crosstable_add_totals_svy(
        out,
        data = data,
        dep_var = dep_var,
        indep = indep,
        showNA = showNA,
        translations = translations,
        call = call,
        categories_treated_as_na = categories_treated_as_na
      )
    }
    out
  })

  # Finalize and arrange output
  result <- crosstable_finalize_output(output, indep, indep_labels, dep_cols)
  result
}
