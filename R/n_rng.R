# The templates of n_range() and n_range2(). One that is not a string used
# to give "[300-NA]", or "" (#710).
check_glue_templates <- function(args, call = rlang::caller_env()) {
  for (arg in c("glue_template_1", "glue_template_2")) {
    check_arg(
      args[[arg]],
      validate_string_rule(),
      arg = arg,
      global = TRUE,
      call = call
    )
  }
}

glue_together_range <- function(
  n,
  glue_template_1,
  glue_template_2
) {
  if (is.null(n) || all(is.na(n))) {
    return("")
  }
  n <-
    range(n, na.rm = TRUE) |>
    unique()

  if (all(n %in% c(Inf, -Inf))) {
    return("")
  }

  template <-
    if (length(n) == 1 && rlang::is_string(glue_template_1)) {
      glue_template_1
    } else if (rlang::is_string(glue_template_2)) {
      glue_template_2
    } else {
      ""
    }

  glue::glue(template)
}

#' Decide which crowd `n_rng()` counts
#'
#' `crowd = NULL` follows `mesos_group`: the target group when one is given,
#' every row otherwise. A crowd that needs a group it cannot identify is an
#' error rather than a count of everyone, which is what made `mesos_var` and
#' `mesos_group` silently ineffective in `n_range()` (#634).
#'
#' @inheritParams n_rng
#' @return String, one of `"all"`, `"target"` or `"others"`.
#' @keywords internal
resolve_n_rng_crowd <- function(
  data,
  crowd = NULL,
  mesos_var = NULL,
  mesos_group = NULL,
  mesos_parent_var = NULL,
  call = rlang::caller_env()
) {
  crowds <- c("all", "target", "others", "parent")
  inferred <- is.null(crowd)
  if (inferred) {
    crowd <- if (is.null(mesos_group)) "all" else "target"
  }
  if (!rlang::is_string(crowd) || !crowd %in% crowds) {
    # A single crowd: the result is one string, unlike makeme()'s list of
    # outputs, so there is nothing to return several counts in
    cli::cli_abort(
      c(
        "{.arg crowd} must be {.code NULL} or one of {.or {.val {crowds}}}.",
        "x" = if (rlang::is_string(crowd)) {
          "It is {.val {crowd}}."
        } else {
          "It is {.obj_type_friendly {crowd}}."
        }
      ),
      call = call
    )
  }
  if (crowd == "all") {
    return(crowd)
  }

  if (!rlang::is_string(mesos_var) || !rlang::is_string(mesos_group)) {
    cli::cli_abort(
      c(
        "{.arg mesos_var} and {.arg mesos_group} must both be strings when {.arg crowd} is {.val {crowd}}.",
        "i" = if (inferred) {
          "{.arg crowd} was not given, and is {.val target} whenever {.arg mesos_group} is."
        }
      ),
      call = call
    )
  }
  if (!mesos_var %in% colnames(data)) {
    cli::cli_abort(
      "{.arg mesos_var}: {.val {mesos_var}} not found in {.arg data}.",
      call = call
    )
  }
  if (crowd == "parent") {
    if (!rlang::is_string(mesos_parent_var)) {
      cli::cli_abort(
        "{.arg mesos_parent_var} must name the column of the parent units when {.arg crowd} is {.val parent}.",
        call = call
      )
    }
    if (!mesos_parent_var %in% colnames(data)) {
      cli::cli_abort(
        "{.arg mesos_parent_var}: {.val {mesos_parent_var}} not found in {.arg data}.",
        call = call
      )
    }
  }
  crowd
}

#' Obtain range of N for a given data set and other settings.
#'
#'
#' @param data Dataset
#' @param dep,indep Character vector, names of (in)dependent variables
#' @param crowd `NULL` (default) or a string, one of `"all"`, `"target"`,
#'   `"others"` or `"parent"`: whose rows to count. `"target"` counts the rows
#'   where `mesos_var` equals `mesos_group`, `"others"` the rows where it does
#'   not, `"parent"` the rows of the target's parent unit as in [makeme()],
#'   and `"all"` every row whatever `mesos_var` and `mesos_group` are. `NULL`
#'   means `"target"` when `mesos_group` is given and `"all"` when it is not.
#'   `"target"`, `"others"` and `"parent"` need both `mesos_var` and
#'   `mesos_group`, and `"parent"` also `mesos_parent_var`.
#' @param mesos_parent_var,parent_includes_target The column of the parent
#'   units and whether the parent includes the target, for
#'   `crowd = "parent"`, as in [makeme()].
#' @param mesos_var Optional, NULL or string specifying name of variable used to
#'   split dataset.
#' @param mesos_group Optional, NULL or string specifying value in `mesos_var`
#' indicating the target group.
#' @param glue_template_1,glue_template_2 String, for the case of a single
#' value (1) or a range with minimum-maximum of values (2).
#' @param call Environment of the function to name in error messages.
#'
#' @return Always a string.
#' @keywords internal
n_rng <- function(
  data,
  dep,
  indep = NULL,
  crowd = NULL,
  mesos_var = NULL,
  mesos_group = NULL,
  mesos_parent_var = NULL,
  parent_includes_target = FALSE,
  glue_template_1 = "{n}",
  glue_template_2 = "[{n[1]}-{n[2]}]",
  call = rlang::caller_env()
) {
  # Returns a string for any valid input; an invalid crowd is an error
  # args <- check_options(call = match.call(),
  #                       ignore_args = .saros.env$ignore_args,
  #                       defaults_env = global_settings_get(fn_name = "n_rng"),
  #                       default_values = formals(n_rng))

  deps <- as.character(unique(dep))
  deps <- deps[!is.na(deps)]
  indeps <- as.character(unique(indep))
  indeps <- indeps[!is.na(indeps)]

  crowd <- resolve_n_rng_crowd(
    data = data,
    crowd = crowd,
    mesos_var = mesos_var,
    mesos_group = mesos_group,
    mesos_parent_var = mesos_parent_var,
    call = call
  )

  keep_rows <- makeme_keep_rows(
    data = data,
    crwd = crowd,
    mesos_var = mesos_var,
    mesos_group = mesos_group,
    mesos_parent_var = mesos_parent_var,
    parent_includes_target = parent_includes_target,
    call = call
  )
  # A row with no value for mesos_var is in neither the target nor the others,
  # as in makeme(), which subsets with dplyr::filter()
  keep_rows[is.na(keep_rows)] <- FALSE
  data <- data[keep_rows, , drop = FALSE]

  n <-
    lapply(deps, function(d) {
      if (length(indeps) > 0) {
        lapply(indeps, function(i) {
          out <-
            dplyr::filter(
              data,
              dplyr::if_all(
                .cols = tidyselect::all_of(c(d, i)),
                .fns = ~ !is.na(.x)
              )
            ) |>
            nrow()
          return(out)
        }) |>
          unlist()
      } else {
        out <-
          dplyr::filter(
            data,
            dplyr::if_all(
              .cols = tidyselect::all_of(c(d)),
              .fns = ~ !is.na(.x)
            )
          ) |>
          nrow()
        return(out)
      }
    }) |>
    unlist()

  glue_together_range(
    n = n,
    glue_template_1 = glue_template_1,
    glue_template_2 = glue_template_2
  )
}

#' Provides a range (or single value) for N in data, given dep and indep
#'
#' @description
#' Counts the respondents behind each dependent variable -- those with a value
#' for it and for `indep`, if given -- and returns the count as a string, or
#' the smallest and largest count when the dependent variables differ.
#'
#' With `mesos_var` and `mesos_group` the count is that of the target group,
#' as [makeme()] draws it for `crowd = "target"`. Set `crowd` to count the
#' others, the target's parent unit, or everyone, instead.
#'
#' @inheritParams n_rng
#' @param dep,indep Tidyselect syntax
#' @return String.
#' @export
#'
#' @examples
#' n_range(data = ex_survey, dep = b_1:b_3, indep = x1_sex)
#'
#' # The target group, and everyone else
#' n_range(
#'   data = ex_survey, dep = b_1:b_3,
#'   mesos_var = "f_uni", mesos_group = "Uni of A"
#' )
#' n_range(
#'   data = ex_survey, dep = b_1:b_3,
#'   mesos_var = "f_uni", mesos_group = "Uni of A", crowd = "others"
#' )
n_range <- function(
  data,
  dep,
  indep = NULL,
  mesos_var = NULL,
  mesos_group = NULL,
  crowd = NULL,
  glue_template_1 = "{n}",
  glue_template_2 = "[{n[1]}-{n[2]}]",
  mesos_parent_var = NULL,
  parent_includes_target = FALSE
) {
  check_arg(
    data,
    validate_rule(is.data.frame, "a data frame"),
    arg = "data"
  )
  dep_enq <- rlang::enquo(arg = dep)
  dep_pos <- tidyselect::eval_select(dep_enq, data = data)
  indep_enq <- rlang::enquo(arg = indep)
  indep_pos <- tidyselect::eval_select(indep_enq, data = data)

  args <- check_options(
    call = match.call(),
    ignore_args = .saros.env$ignore_args,
    defaults_env = global_settings_get(fn_name = "n_rng"),
    default_values = formals(n_rng)
  )

  check_glue_templates(args)

  args$data <- data # reinsert after check_options
  args$dep <- names(dep_pos)
  args$indep <- names(indep_pos)
  n_rng(
    data = data,
    dep = args$dep,
    indep = args$indep,
    crowd = args$crowd,
    mesos_var = args$mesos_var,
    mesos_group = args$mesos_group,
    mesos_parent_var = args$mesos_parent_var,
    parent_includes_target = args$parent_includes_target,
    glue_template_1 = args$glue_template_1,
    glue_template_2 = args$glue_template_2
  )
}


#' Obtain range of N for a given `ggobj`.
#'
#'
#' Internal workhorse function for calculating N range from plot data
#'
#' @param data A data frame from a plot object
#' @param glue_template_1,glue_template_2 String, for the case of a single
#' value (1) or a range with minimum-maximum of values (2).
#'
#' @return Always a string.
#' @keywords internal
.n_rng2_impl <- function(
  data,
  glue_template_1 = "{n}",
  glue_template_2 = "[{n[1]}-{n[2]}]"
) {
  # A categorical summary from makeme() carries `.count_per_dep`: the number
  # of respondents behind each dependent variable, however the independent
  # variable splits them. The range across the dependent variables is the
  # figure's N. `.count_per_indep_group` is the N of a single bar group, and
  # ranging over it reported the smallest and largest group rather than the
  # sample (#621); `add_n_to_indep_label` is where the per-group N belongs.
  n_col <- intersect(
    c(".count_per_dep", ".count_per_indep_group"),
    colnames(data)
  )[1]
  if (is.na(n_col)) {
    # Fallback: calculate N from the number of non-NA rows in the data
    # For int_plot_html plots, check .value (and indep if present)
    if (is_int_plot_html(data)) {
      # int_plot_html - calculate N per variable, then get range
      # Determine which columns to check for complete cases: the value and
      # the independent variable. get_indep_col_names() leaves out the
      # companion columns, such as `.variable_label_original`, which is `NA`
      # in every row for a variable without a label and so made every row
      # incomplete (#647).
      check_cols <- ".value"
      indep_cols <- get_indep_col_names(data)
      if (length(indep_cols) > 0) {
        check_cols <- c(check_cols, indep_cols)
      }

      # Calculate N per variable (group by .variable_name)
      if (".variable_name" %in% colnames(data)) {
        n_per_var <- tapply(
          seq_len(nrow(data)),
          data$.variable_name,
          function(idx) {
            sum(stats::complete.cases(data[idx, check_cols, drop = FALSE]))
          }
        )
        n <- range(n_per_var, na.rm = TRUE)
      } else {
        # Fallback if no .variable_name column
        n <- sum(stats::complete.cases(data[, check_cols, drop = FALSE]))
      }
    } else {
      # Other ggplot objects - use all columns
      n <- nrow(data[stats::complete.cases(data), , drop = FALSE])
    }
    return(glue_together_range(
      n = n,
      glue_template_1 = glue_template_1,
      glue_template_2 = glue_template_2
    ))
  }

  n <- suppressWarnings(unique(range(
    data[[n_col]],
    na.rm = TRUE
  )))

  # Check for infinite values (happens when all values are NA or vector is empty)
  if (any(is.infinite(n))) {
    cli::cli_warn(c(
      "No valid sample sizes found in {.code {n_col}}.",
      "i" = "All values are NA or the vector is empty.",
      "i" = "Returning 0 for N range."
    ))
    return("0")
  }

  glue_together_range(
    n = n,
    glue_template_1 = glue_template_1,
    glue_template_2 = glue_template_2
  )
}

#' Provides a range (or single value) for N in a plot object from `makeme()`
#'
#' @description
#' Takes a plot object from `makeme()` and returns the sample size (N) as a
#' formatted string: the number of respondents behind each dependent variable,
#' given as a range when the dependent variables differ. With an independent
#' variable this is still the whole sample, not the sizes of the smallest and
#' largest group; use `add_n_to_indep_label = TRUE` in [makeme()] to show the
#' N of each group in its label. Works with both `ggplot2` objects and
#' `mschart` objects.
#'
#' @param plot_obj A plot object from `makeme()` - either a `ggplot2` object or an `ms_chart` object
#' @param ... Additional parameters passed to the specific method
#' @param glue_template_1,glue_template_2 String, for the case of a single
#'   value (1) or a range with minimum-maximum of values (2).
#'
#' @return String.
#' @export
#' @examples
#' # With ggplot2 (cat_plot_html)
#' n_range2(makeme(data = ex_survey, dep = b_1:b_3))
#'
#' # With mschart (cat_plot_docx)
#' n_range2(
#'   makeme(data = ex_survey, dep = b_1:b_3,
#'          type = "cat_plot_docx", docx_return_object = TRUE)
#' )
n_range2 <- function(
  plot_obj,
  ...
) {
  # Manual dispatch to handle namespaced ggplot2 classes
  if (inherits(plot_obj, "gg") || inherits(plot_obj, "ggplot")) {
    return(n_range2.ggplot(plot_obj, ...))
  } else if (inherits(plot_obj, "ms_chart")) {
    return(n_range2.ms_chart(plot_obj, ...))
  } else {
    return(n_range2.default(plot_obj, ...))
  }
}

#' @export
#' @rdname n_range2
n_range2.ggplot <- function(
  plot_obj,
  glue_template_1 = "{n}",
  glue_template_2 = "[{n[1]}-{n[2]}]"
) {
  if (!ggplot2::is_ggplot(plot_obj)) {
    cli::cli_warn("{.arg plot_obj} must be a ggplot2-object, returning NULL.")
    return(NULL)
  }

  data <- plot_obj$data

  args <- check_options(
    call = match.call(),
    ignore_args = .saros.env$ignore_args,
    defaults_env = global_settings_get(fn_name = "n_rng"),
    default_values = formals(n_rng)
  )
  check_glue_templates(args)

  .n_rng2_impl(
    data = data,
    glue_template_1 = args$glue_template_1,
    glue_template_2 = args$glue_template_2
  )
}

#' @export
#' @rdname n_range2
n_range2.ms_chart <- function(
  plot_obj,
  glue_template_1 = "{n}",
  glue_template_2 = "[{n[1]}-{n[2]}]"
) {
  # Extract data from mschart object
  data <- plot_obj$data

  if (!(inherits(data, "data.frame") && nrow(data) > 0)) {
    cli::cli_warn(
      "{.arg plot_obj} must be an mschart object with a nrow>0 data in it. Returning NULL."
    )
    return(NULL)
  }

  args <- check_options(
    call = match.call(),
    ignore_args = .saros.env$ignore_args,
    defaults_env = global_settings_get(fn_name = "n_rng"),
    default_values = formals(n_rng)
  )
  check_glue_templates(args)

  .n_rng2_impl(
    data = data,
    glue_template_1 = args$glue_template_1,
    glue_template_2 = args$glue_template_2
  )
}

#' @export
#' @rdname n_range2
n_range2.default <- function(plot_obj, ...) {
  cli::cli_abort(
    c(
      "{.arg n_range2} requires a plot object from {.fn makeme}.",
      "i" = "Received object of class: {.cls {class(plot_obj)}}",
      "i" = "Expected: {.cls gg} (from {.code type='cat_plot_html'}) or {.cls ms_chart} (from {.code type='cat_plot_docx', docx_return_object=TRUE})"
    )
  )
}
