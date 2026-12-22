# The kind of a variable, for the choice of test: integers are numbers too,
# and an ordered factor is a factor with an order (#718)
test_var_kind <- function(v) {
  if (is.ordered(v)) {
    "ordered"
  } else if (is.factor(v)) {
    "factor"
  } else if (is.numeric(v)) {
    "numeric"
  } else {
    class(v)[1]
  }
}

# Spearman's rank correlation, of the level codes for an ordered factor.
# cor.test() takes no factor, and the p-value of an ordered factor was always
# NA (#718). Survey answers have ties, for which no exact p-value exists:
# then the normal approximation, without cor.test()'s warning.
spearman_p_value <- function(y, x) {
  ok <- !is.na(y) & !is.na(x)
  y <- as.numeric(y[ok])
  x <- as.numeric(x[ok])
  ties <- anyDuplicated(y) > 0 || anyDuplicated(x) > 0
  stats::cor.test(
    y,
    x,
    method = "spearman",
    exact = if (ties) FALSE
  )$p.value
}

find_test2 <- function(y, x = NULL) {
  # Determine the type of the vectors
  y_type <- class(y)[1]
  x_type <- class(x)[1]
  y_kind <- test_var_kind(y)
  x_kind <- if (!is.null(x)) test_var_kind(x)

  # Initialize dataframe to store test results
  result <- data.frame(
    .bi_test = NA_character_,
    .p_value = NA_real_,
    y_type = y_type,
    x_type = if (is.null(x)) NA_character_ else x_type
  )

  if (is.null(x)) {
    if (y_kind == "numeric") {
      # One-sample t-test against mean of 0
      result$.p_value <-
        tryCatch(
          expr = {
            stats::t.test(y, mu = 0)$p.value
          },
          error = function(e) NA_real_
        )
      result$.bi_test <- "One-sample t-test"
    } else if (y_kind %in% c("factor", "ordered")) {
      # Chi-squared goodness-of-fit test for uniform distribution
      result$.p_value <-
        tryCatch(
          expr = {
            stats::chisq.test(table(y, useNA = "no"))$p.value
          },
          error = function(e) NA_real_
        )
      result$.bi_test <- "Chi-squared Goodness-of-Fit Test"
    }
  } else {
    # Select the test based on the kind of y and x
    if (y_kind == "numeric" && x_kind == "factor") {
      # ANOVA
      result$.p_value <-
        tryCatch(
          expr = {
            summary(stats::aov(y ~ x))[[1]]$`Pr(>F)`[1]
          },
          error = function(e) NA_real_
        )
      result$.bi_test <- "ANOVA"
    } else if (y_kind == "factor" && x_kind == "numeric") {
      # The numbers of `indep` by the categories of `dep`: the roles are
      # swapped, and the name of the test says so (#718)
      result$.p_value <-
        tryCatch(
          expr = {
            summary(stats::aov(x ~ y))[[1]]$`Pr(>F)`[1]
          },
          error = function(e) NA_real_
        )
      result$.bi_test <- "ANOVA (indep by dep)"
    } else if (y_kind == "factor" && x_kind == "factor") {
      # Chi-squared test

      result$.p_value <-
        tryCatch(
          expr = {
            suppressWarnings(stats::chisq.test(table(
              y,
              x,
              useNA = "no"
            )))$p.value
          },
          error = function(e) NA_real_
        )
      # Pearson's test of independence on the cross-table, not a
      # goodness-of-fit test, which compares one variable with given
      # proportions (#738)
      result$.bi_test <- "Chi-squared Test of Independence"
    } else if (y_kind == "ordered" && x_kind == "factor") {
      # Kruskal-Wallis test of the ordered answers by the groups
      result$.p_value <-
        tryCatch(
          expr = {
            stats::kruskal.test(y ~ x)$p.value
          },
          error = function(e) NA_real_
        )
      result$.bi_test <- "Kruskal-Wallis chisq"
    } else if (y_kind == "factor" && x_kind == "ordered") {
      # The ordered `indep` by the categories of `dep`. The test ranked the
      # level codes of the unordered `dep` by the groups of `indep` (#718).
      result$.p_value <-
        tryCatch(
          expr = {
            stats::kruskal.test(x ~ y)$p.value
          },
          error = function(e) NA_real_
        )
      result$.bi_test <- "Kruskal-Wallis chisq (indep by dep)"
    } else if (
      y_kind %in% c("numeric", "ordered") &&
        x_kind %in% c("numeric", "ordered")
    ) {
      # Spearman's rank correlation, also for two numeric variables: survey
      # scales are often skewed and have few distinct values (#718)
      result$.p_value <-
        tryCatch(
          expr = spearman_p_value(y, x),
          error = function(e) NA_real_
        )
      result$.bi_test <- "Spearman Rank Correlation"
    } else {
      cli::cli_warn(
        "Unable to find a suitable statistical test for y: {y_type} and x: {x_type}."
      )
    }
  }

  # Return the result dataframe
  result
}
