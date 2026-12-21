# girafe() made an interactive figure only for a plot with fill levels. The
# bars of theme_plot_html have one colour and no fill levels, so the figure
# came back as the ggplot, and the tooltips of its interactive layer were
# lost (#706).

theme_plot <- function() {
  themes <- data.frame(
    theme = c(rep("Habits", 4), rep("Policies", 4)),
    variable = c(paste0("e_", 1:4), paste0("p_", 1:4))
  )
  makeme(ex_survey, type = "theme_plot_html", themes = themes)
}

# girafe() in knitr, rendering to `to`
girafe_rendering <- function(p, to) {
  withr::local_options(knitr.in.progress = TRUE)
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  knitr::opts_knit$set(rmarkdown.pandoc.to = to)
  withr::defer(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  girafe(p)
}

test_that("a theme_plot_html figure becomes interactive, with its tooltips", {
  p <- theme_plot()
  # Positive control: the plot has no fill levels and has tooltips.
  expect_null(get_fill_levels(p))
  tooltips <- ggplot2::ggplot_build(p)$data[[1]]$tooltip
  expect_gt(length(tooltips), 0)

  w <- girafe(p)
  expect_s3_class(w, "girafe")
  first_tooltip <- strsplit(tooltips[1], "\n", fixed = TRUE)[[1]][1]
  expect_true(grepl(first_tooltip, w$x$html, fixed = TRUE))
})

test_that("a plot without fill levels stays a ggplot outside HTML", {
  p <- theme_plot()
  expect_true(ggplot2::is_ggplot(girafe(p, interactive = FALSE)))
  expect_true(ggplot2::is_ggplot(girafe_rendering(p, "docx")))
  expect_s3_class(girafe_rendering(p, "html"), "girafe")
})

test_that("any ggplot without a fill mapping becomes interactive", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggiraph::geom_point_interactive(ggplot2::aes(tooltip = rownames(mtcars)))
  expect_s3_class(girafe(p), "girafe")
})

test_that("a plot with fill levels is made as before", {
  p <- makeme(ex_survey, dep = b_1:b_2)
  expect_false(is.null(get_fill_levels(p)))
  expect_s3_class(girafe(p), "girafe")
  expect_true(ggplot2::is_ggplot(girafe(p, interactive = FALSE)))
  expect_true(ggplot2::is_ggplot(girafe_rendering(p, "docx")))
})
