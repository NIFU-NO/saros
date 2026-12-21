# Runs crowd_plots_as_tabset() and returns what it prints and what it warns
run_tabset <- function(...) {
  warnings <- character()
  output <- withCallingHandlers(
    utils::capture.output(saros::crowd_plots_as_tabset(...)),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(output = output, warnings = warnings)
}

tabset_plots <- function() {
  saros::makeme(
    data = saros::ex_survey,
    dep = b_1:b_2,
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A"
  )
}

testthat::test_that("crowd_plots_as_tabset(plot_type = 'auto') warns about and skips an element that is not a plot", {
  testthat::skip_if_not_installed("knitr")
  withr::local_dir(withr::local_tempdir())

  res <- run_tabset(
    c(list(a = 1), tabset_plots()),
    plot_type = "auto",
    save = FALSE
  )
  testthat::expect_length(res$warnings, 2)
  testthat::expect_match(res$warnings[1], "first non-NULL element is not a valid ggplot")
  testthat::expect_match(res$warnings[2], "Plot .a. is not a valid ggplot")
  testthat::expect_equal(
    grep("^#####", res$output, value = TRUE),
    c("##### Target", "##### Others")
  )
})

testthat::test_that("crowd_plots_as_tabset(plot_type = 'auto') falls back to .category, then warns", {
  testthat::skip_if_not_installed("knitr")
  withr::local_dir(withr::local_tempdir())

  # Neither bars nor violins, and no .category column: the type is a guess
  points <- ggplot2::ggplot(
    data.frame(x = 1:3, y = 1:3),
    ggplot2::aes(x = x, y = y)
  ) +
    ggplot2::geom_point()
  res <- run_tabset(list(p = points), plot_type = "auto", fig_height = 3)
  testthat::expect_true(any(grepl("Could not auto-detect plot type", res$warnings)))
  testthat::expect_true("##### p" %in% res$output)

  # A .category column says it is a plot of categories
  points$data$.category <- factor(c("a", "b", "c"))
  res <- run_tabset(list(p = points), plot_type = "auto", fig_height = 3)
  testthat::expect_false(any(grepl("Could not auto-detect", res$warnings)))
  testthat::expect_true("##### p" %in% res$output)
})

testthat::test_that("crowd_plots_as_tabset(fig_height = ) sets the height of the figures", {
  testthat::skip_if_not_installed("knitr")
  withr::local_dir(withr::local_tempdir())
  old <- knitr::opts_template$get()
  withr::defer(knitr::opts_template$restore(old))

  run_tabset(tabset_plots(), save = FALSE, fig_height = 5)
  testthat::expect_equal(knitr::opts_template$get("fig")$fig.height, 5)
})

testthat::test_that("crowd_plots_as_tabset(pagebreak = 'always') breaks the page between plots only", {
  testthat::skip_if_not_installed("knitr")
  withr::local_dir(withr::local_tempdir())
  plots <- tabset_plots()

  out <- run_tabset(plots, save = FALSE, pagebreak = "always")$output
  testthat::expect_equal(sum(out == "\\newpage"), 1L)
  testthat::expect_true(which(out == "\\newpage") > which(out == "##### Target"))
  testthat::expect_true(which(out == "\\newpage") < which(out == "##### Others"))

  out <- run_tabset(plots, save = FALSE, pagebreak = "never")$output
  testthat::expect_equal(sum(out == "\\newpage"), 0L)

  # Nothing to break between with one plot
  out <- run_tabset(plots[1], save = FALSE, pagebreak = "always")$output
  testthat::expect_equal(sum(out == "\\newpage"), 0L)
})
