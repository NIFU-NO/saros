# Figures for PowerPoint: no taller than a slide, and divided over several
# slides when that is not enough

# Runs `code` as knitr does for PowerPoint, in a chunk with figures of
# `height` inches, in a document whose `fig-height` is `slide`
in_pptx <- function(code, slide = 3.2, height = slide, to = "pptx") {
  withr::local_options(knitr.in.progress = TRUE)
  old_to <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  old_chunk <- knitr::opts_chunk$get("fig.height")
  old_current <- knitr::opts_current$get("fig.height")
  withr::defer({
    knitr::opts_knit$set(rmarkdown.pandoc.to = old_to)
    knitr::opts_chunk$set(fig.height = old_chunk)
    knitr::opts_current$set(fig.height = old_current)
  })
  knitr::opts_knit$set(rmarkdown.pandoc.to = to)
  knitr::opts_chunk$set(fig.height = slide)
  knitr::opts_current$set(fig.height = height)
  withr::local_pdf(NULL, width = 9, height = 3.2)
  force(code)
}

battery <- function(n = 10) {
  data <- ex_survey
  levels <- c("Disagree", "Neither", "Agree")
  for (i in seq_len(n)) {
    answers <- factor(rep_len(levels[c(1, 2, 3, 3, i %% 3 + 1)], 300), levels)
    attr(answers, "label") <- paste0(
      "Do you agree? - Statement ", i, " about how leaders follow up on staff"
    )
    data[[paste0("q_", i)]] <- answers
  }
  data$unit <- factor(rep_len(paste("Unit", 1:25), 300), paste("Unit", 1:25))
  data
}

bars <- function(p) {
  slide_rows(p)$key
}

test_that("a figure height is capped at that of a slide in PowerPoint alone", {
  tall <- function() {
    fig_height_h_barchart(n_y = 20, n_cats_y = 5, max_chars_labels_y = 80)
  }
  expect_gt(tall(), 3.2)
  expect_equal(in_pptx(tall()), 3.2)
  expect_equal(in_pptx(tall(), slide = 5), 5)
  expect_equal(in_pptx(tall(), to = "docx"), tall())
  # One that is lower stays as it is
  low <- fig_height_h_barchart(n_y = 1, n_cats_y = 2)
  expect_equal(in_pptx(fig_height_h_barchart(n_y = 1, n_cats_y = 2)), low)

  p <- makeme(battery(), dep = q_1:q_10)
  expect_gt(fig_height_h_barchart2(p), 3.2)
  expect_equal(in_pptx(fig_height_h_barchart2(p)), 3.2)
})

test_that("girafe() divides a chart too tall for a slide, with every bar once", {
  data <- battery()
  plots <- list(
    univariate = makeme(data, dep = q_1:q_10),
    bivariate = makeme(data, dep = q_1:q_10, indep = x1_sex),
    inverse = makeme(data, dep = q_1:q_10, indep = x1_sex, inverse = TRUE),
    many_groups = makeme(data, dep = q_1, indep = unit),
    counts = makeme(data, dep = q_1:q_10, data_label = "count"),
    boxes = makeme(data, dep = c_1:c_2, indep = unit, type = "int_plot_html")
  )
  for (name in names(plots)) {
    p <- plots[[name]]
    pages <- in_pptx(girafe(p))
    expect_s3_class(pages, "saros_slide_pages")
    expect_gt(length(pages), 1)
    expect_setequal(unlist(lapply(pages, bars)), bars(p))
    expect_equal(sum(lengths(lapply(pages, bars))), length(bars(p)))
    expect_equal(sum(vapply(pages, function(x) nrow(x$data), 1)), nrow(p$data))
    expect_no_error(in_pptx(lapply(pages, ggplot2::ggplotGrob)))
  }
  # The plot itself is unchanged, layers included
  expect_true(ggplot2::is_ggplot(plots$boxes))
  expect_length(unique(plots$boxes$layers[[length(plots$boxes$layers)]]$data$unit), 25)
})

test_that("the slides follow the order of the figure, from the top", {
  data <- battery()
  first <- function(p) as.character(plot_x(p, p$data))

  pages <- in_pptx(girafe(makeme(data, dep = q_1:q_10)))
  expect_match(first(pages[[1]]), "Statement [1-5] ", all = TRUE)

  # Box plots have the first group at the bottom
  p <- makeme(data, dep = c_1, indep = unit, type = "int_plot_html")
  pages <- in_pptx(girafe(p))
  expect_true("Unit 25" %in% first(pages[[1]]))
  expect_true("Unit 1" %in% first(pages[[length(pages)]]))
})

test_that("a question stays on one slide with all its groups", {
  p <- makeme(battery(), dep = q_1:q_10, indep = x1_sex)
  pages <- in_pptx(girafe(p))
  on <- lapply(pages, function(x) unique(x$data$.variable_name))
  expect_length(unlist(on), 10)
})

test_that("the slides share the axis of the values, the colours and attributes", {
  p <- makeme(battery(), dep = q_1:q_10, data_label = "count")
  attr(p$data, "dep_label_prefix") <- "Do you agree?"
  pages <- in_pptx(girafe(p))
  axis <- lapply(pages, function(x) {
    ggplot2::ggplot_build(x)$layout$panel_scales_y[[1]]$range$range
  })
  expect_length(unique(axis), 1)
  for (page in pages) {
    expect_equal(levels(page$data$.category), levels(p$data$.category))
    expect_equal(attr(page$data, "dep_label_prefix"), "Do you agree?")
  }
})

test_that("girafe() leaves a figure whole when it fits or cannot be divided", {
  data <- battery()
  whole <- function(p, ...) ggplot2::is_ggplot(in_pptx(girafe(p), ...))
  tall <- makeme(data, dep = q_1:q_10)

  expect_true(whole(makeme(data, dep = b_1:b_2)))
  expect_true(whole(makeme(data, dep = q_1)))
  # Positive control, and the same plot where it is not to be divided
  expect_false(whole(tall))
  expect_true(whole(tall, to = "docx"))
  expect_true(whole(tall, slide = 12))
  expect_true(whole(tall, height = 2))
  expect_true(whole(makeme(data, dep = q_1:q_10, vertical = TRUE)))
  expect_true(whole(
    ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  ))
})

test_that("printing the slides draws one figure for each", {
  pages <- in_pptx(girafe(makeme(battery(), dep = q_1:q_10)))
  file <- withr::local_tempfile(fileext = ".pdf")
  pattern <- sub("\\.pdf$", "_%d.svg", file)
  grDevices::svg(pattern, onefile = FALSE)
  print(pages)
  grDevices::dev.off()
  drawn <- Sys.glob(sub("%d", "*", pattern, fixed = TRUE))
  withr::defer(unlink(drawn))
  expect_length(drawn, length(pages))
})

test_that("assign_pages() uses few pages and fills them evenly", {
  # Not 4, 4 and 2
  expect_setequal(table(assign_pages(rep(1, 10), 4)), c(3, 3, 4))
  expect_equal(max(assign_pages(rep(1, 4), 4)), 1)
  # Taller than a page: one of its own
  expect_equal(assign_pages(c(1, 9, 1), 4), 1:3)
})

test_that("the tabset has figures no taller than a slide", {
  code <- character()
  local_mocked_bindings(
    knit_child = function(text, ...) {
      code <<- c(code, text)
      ""
    },
    .package = "knitr"
  )
  plots <- makeme(
    ex_survey, dep = c_1:c_2, indep = x1_sex, type = "int_plot_html",
    crowd = c("target", "others"), mesos_var = "f_uni", mesos_group = "Uni of A"
  )
  heights <- function(...) {
    code <<- character()
    capture.output(crowd_plots_as_tabset(plots, plot_type = "int_plot_html", ...))
    found <- regmatches(code, regexpr("fig\\.height = [0-9.]+", code))
    unique(as.numeric(sub(".*= ", "", found)))
  }
  expect_equal(heights(), 6)
  expect_equal(in_pptx(heights()), 3.2)
  expect_equal(in_pptx(heights(fig_height = 2)), 2)
})
