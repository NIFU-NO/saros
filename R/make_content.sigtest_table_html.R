#' @export
make_content.sigtest_table_html <-
  function(...) {
    dots <- rlang::list2(...)

    data <- dots$data

    if (!rlang::is_string(dots$translations$sigtest_variable_header_1)) {
      cli::cli_abort(
        "{.arg translations$sigtest_variable_header_1} must be a string, not {.obj_type_friendly {dots$translations$sigtest_variable_header_1}}."
      )
    }
    if (!rlang::is_string(dots$translations$sigtest_variable_header_2)) {
      cli::cli_abort(
        "{.arg translations$sigtest_variable_header_2} must be a string, not {.obj_type_friendly {dots$translations$sigtest_variable_header_2}}."
      )
    }

    # Resolved once per indep rather than per dep/indep pair: the order does
    # not vary with the dependent variable, and data_summary can be large.
    indep_levels <- stats::setNames(
      lapply(
        dots$indep,
        function(indep) {
          get_indep_level_order(
            data_summary = dots$data_summary,
            data = data,
            indep = indep
          )
        }
      ),
      dots$indep
    )

    out <-
      tidyr::expand_grid(y = dots$dep, x = dots$indep) |>
      dplyr::rowwise() |>
      dplyr::group_map(
        .keep = TRUE,
        .f = ~ {
          # `[[` rather than `$`: with no `indep` there is no `x` column at
          # all, and `$` warns once per access for a column a tibble does not
          # have (#609). Both are read once, up front, so the checks below
          # cannot reintroduce that.
          y_var <- .x[["y"]]
          x_var <- .x[["x"]]
          if (!rlang::is_string(x_var)) {
            x_var <- NULL
          }

          if (rlang::is_string(y_var) && (is.null(x_var) || y_var != x_var)) {
            # Filter out NAs, keeping only the two columns tested: the
            # filter copies every column it keeps, for each pair (#709)
            if (rlang::is_string(x_var)) {
              data2 <- data[
                !is.na(data[[y_var]]) &
                  !is.na(data[[x_var]]),
                c(y_var, x_var),
                drop = FALSE
              ]
            } else {
              data2 <- data[!is.na(data[[y_var]]), y_var, drop = FALSE]
            }

            y <- data2[[y_var]]
            x <- if (rlang::is_string(x_var)) data2[[x_var]]

            stat_result <- find_test2(y = y, x = x)

            # Rename the placeholder columns before anything is bound to them,
            # so that variables actually named `x` or `y` cannot collide with
            # them. A long-format descriptives table keeps the name of `indep`
            # as its grouping column.
            names(.x)[
              names(.x) == "y"
            ] <- dots$translations$sigtest_variable_header_1
            names(.x)[
              names(.x) == "x"
            ] <- dots$translations$sigtest_variable_header_2

            # A numeric `indep` has no groups: the descriptives are those of
            # `dep` without `indep`, and `n_pairs` is the number who answered
            # both, which the test used. They were grouped by each value of
            # `indep`, a row for each (#718).
            x_is_numeric <- !is.null(x) && is.numeric(x)

            if (nrow(stat_result) >= 1) {
              .x[[".bi_test"]] <- stat_result$.bi_test
              .x[[".p_value"]] <- stat_result$.p_value
              if (x_is_numeric) {
                .x[["n_pairs"]] <- nrow(data2)
              }

              .x <- cbind(
                .x,
                simple_descriptives(
                  data = data, # Not data2, because we want total n
                  y_var = y_var,
                  x_var = if (!x_is_numeric) x_var,
                  # The statistics skip missing answers; showNA decides
                  # whether the group of a missing indep is shown. With
                  # na.rm = FALSE, IQR() stopped at a missing answer (#734).
                  na.rm = TRUE,
                  drop_na_group = dots$showNA %in% c("never"),
                  table_wide = dots$table_wide,
                  n_categories_limit = dots$n_categories_limit,
                  x_levels = if (rlang::is_string(x_var) && !x_is_numeric) {
                    indep_levels[[x_var]]
                  }
                )
              )
            }
            .x
          }
        }
      ) |>
      dplyr::bind_rows()
    if (!is.null(out$.p_value)) {
      out[[".p_value"]] <- scales::pvalue(out$.p_value)
    }

    attach_dep_label_prefix(out, dots$main_question)
  }
