# #792: with an indep, the plot data has one set of proportions for each category of
# indep. The text added them up, which gave shares above 1.

mesos_plots <- function(data = saros.base::ex_survey, dep = c("a_1", "a_2"), ...) {
  makeme(
    data = data,
    dep = tidyselect::all_of(dep),
    type = "cat_plot_html",
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    ...
  )
}

# The shares behind the text, one string for each variable
shares <- function(plots, ...) {
  txt_from_cat_mesos_plots(
    plots,
    min_prop_diff = -1,
    digits = 6,
    glue_str_pos = "{var}: {group_1} {group_2}",
    glue_str_neg = "{var}: {group_1} {group_2}",
    ...
  )
}

# Some respondents without a value of indep
missing_indep <- function() {
  data <- saros.base::ex_survey
  data$x1_sex[seq(1, nrow(data), by = 5)] <- NA
  data
}

testthat::test_that("the text gives the share in the whole group with an indep", {
  # 21 and 34 of 66 in the target, 88 and 103 of 234 among the others
  testthat::expect_equal(
    shares(mesos_plots(indep = x1_sex)),
    c("Agreement #1: 0.318182 0.376068", "Agreement #2: 0.515152 0.440171")
  )
  # Neither differs by 10 percentage points, so there is no text
  testthat::expect_length(txt_from_cat_mesos_plots(mesos_plots(indep = x1_sex)), 0)
})

testthat::test_that("the shares are those of the plots without an indep", {
  dep <- paste0("p_", 1:4)
  for (n in 1:3) {
    for (flip in c(FALSE, TRUE)) {
      testthat::expect_equal(
        shares(
          mesos_plots(dep = dep, indep = x1_sex),
          n_highest_categories = n,
          flip_to_lowest_categories = flip
        ),
        shares(
          mesos_plots(dep = dep),
          n_highest_categories = n,
          flip_to_lowest_categories = flip
        )
      )
    }
  }
})

testthat::test_that("no share is above 1 with an indep", {
  for (data in list(saros.base::ex_survey, missing_indep())) {
    for (showNA in c("ifany", "never", "always")) {
      for (totals in c(FALSE, TRUE)) {
        txt <- shares(
          mesos_plots(
            data = data,
            dep = paste0("p_", 1:4),
            indep = x1_sex,
            showNA = showNA,
            totals = totals
          ),
          n_highest_categories = 3
        )
        values <- as.numeric(unlist(strsplit(sub("^.*: ", "", txt), " ")))
        testthat::expect_length(values, 8)
        testthat::expect_true(all(values >= 0 & values <= 1))
      }
    }
  }
})

testthat::test_that("the total group gives the share when the plot has one", {
  # With showNA = "never" the respondents without a value of indep are in the
  # total group only
  testthat::expect_equal(
    shares(mesos_plots(missing_indep(), indep = x1_sex, totals = TRUE, showNA = "never")),
    shares(mesos_plots(missing_indep(), showNA = "never"))
  )
  # Without a total group, the text covers the respondents in the plot
  shown <- missing_indep()
  shown <- shown[!is.na(shown$x1_sex), ]
  testthat::expect_equal(
    shares(mesos_plots(missing_indep(), indep = x1_sex, showNA = "never")),
    shares(mesos_plots(shown, showNA = "never"))
  )
})

testthat::test_that("the groups of indep need not have a category in common", {
  data <- saros.base::ex_survey
  target <- data$f_uni == "Uni of A"
  data$a_1[target] <- ifelse(data$x1_sex[target] == "Males", "No", "Yes")
  # 32 women of 66 answered Yes, and all of the women did
  testthat::expect_match(
    shares(mesos_plots(data, dep = "a_1", indep = x1_sex)),
    "0.484848 0.376068",
    fixed = TRUE
  )
})

testthat::test_that("the shares are weighted for survey data with an indep", {
  testthat::skip_if_not_installed("srvyr")
  data <- missing_indep()
  data$w <- rep(c(0.5, 1, 2), length.out = nrow(data))
  design <- srvyr::as_survey_design(data, weights = w)
  testthat::expect_equal(
    shares(mesos_plots(design, indep = x1_sex)),
    shares(mesos_plots(design))
  )
  testthat::expect_equal(
    shares(mesos_plots(design, indep = x1_sex, totals = TRUE, showNA = "never")),
    shares(mesos_plots(design, showNA = "never"))
  )
})

testthat::test_that("plot data of several groups without counts gives a warning and no text", {
  by_hand <- function(prop) {
    data.frame(
      .variable_label = "Q",
      .category = factor(rep(c("No", "Yes"), 2)),
      .category_order = rep(1:2, 2),
      .proportion = prop,
      sex = rep(c("Men", "Women"), each = 2)
    )
  }
  plots <- list(by_hand(c(0.4, 0.6, 0.3, 0.7)), by_hand(c(0.8, 0.2, 0.9, 0.1)))
  testthat::expect_warning(
    txt <- txt_from_cat_mesos_plots(plots),
    "Cannot work out the proportions"
  )
  testthat::expect_length(txt, 0)

  # With the counts, the text has the share over both groups
  plots[[1]]$.count <- c(4, 6, 27, 63)
  plots[[2]]$.count <- c(8, 2, 9, 1)
  testthat::expect_equal(shares(plots), "Q: 0.69 0.15")
})
