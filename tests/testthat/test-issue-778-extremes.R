# #778: the interval outputs do not show answers of single respondents. No
# minimum, maximum or outliers without `show_extremes`, and no median, MAD or
# IQR for groups with fewer valid answers than `hide_median_if_n_below`.

# 30 valid answers in "large" and 12 in "small"; 99 is an outlier in "large"
int_data <- function() {
  data <- data.frame(
    q1 = c(seq(10, 24, by = 0.5), 99, 11:22, NA),
    # The questions must have a number in common
    q2 = c(seq(30, 44, by = 0.5), 40, 21:32, 35),
    g = factor(rep(c("small", "large", "small"), c(0, 30, 13)), levels = c("small", "large"))
  )
  attr(data$q1, "label") <- "Years - First"
  attr(data$q2, "label") <- "Years - Second"
  attr(data$g, "label") <- "Group"
  data
}

int_out <- function(type, ..., data = int_data(), dep = "q1", indep = "g") {
  makeme(data = data, dep = tidyselect::all_of(dep), indep = tidyselect::all_of(indep), type = type, ...)
}

# The data drawn by the layers of a geom, without the empty ones
drawn_by <- function(p, geom) {
  is_geom <- vapply(p$layers, function(l) inherits(l$geom, geom), logical(1))
  lapply(which(is_geom), function(i) ggplot2::layer_data(p, i))
}

labels_of <- function(p) drawn_by(p, "GeomLabel")[[1]]

tooltips_of <- function(p) {
  unlist(lapply(p$layers, function(l) {
    if (is.data.frame(l$data) && ".tooltip" %in% names(l$data)) l$data$.tooltip
  }))
}

testthat::test_that("the table has no minimum and maximum unless asked for", {
  out <- int_out("int_table_html")
  testthat::expect_false(any(c("Min", "Max") %in% names(out)))

  out <- int_out("int_table_html", show_extremes = TRUE)
  testthat::expect_equal(out$Max[out$Group == "large"], 99)
  testthat::expect_equal(utils::tail(names(out), 2), c("Min", "Max"))

  out <- int_out("int_table_html", table_columns = c("n_valid", "max"), table_main_question_as_header = FALSE)
  testthat::expect_equal(names(out), c(".variable_label", "Group", "N_valid", "Max"))
})

testthat::test_that("the table has the median, MAD and IQR of large groups only", {
  out <- int_out("int_table_html", totals = TRUE, digits = 2)
  testthat::expect_equal(as.character(out$Group), c("small", "large", "Total"))
  testthat::expect_equal(out$N_valid, c(12, 30, 42))
  for (col in c("Median", "MAD", "IQR")) {
    testthat::expect_equal(is.na(out[[col]]), c(TRUE, FALSE, FALSE), info = col)
  }
  testthat::expect_equal(out$Mean[1], 16.5)
  testthat::expect_false(anyNA(out$SD))

  # The limit is of valid answers: "small" has 13 rows and 12 answers
  median_with <- function(n) int_out("int_table_html", hide_median_if_n_below = n)$Median
  testthat::expect_equal(is.na(median_with(12)), c(FALSE, FALSE))
  testthat::expect_equal(is.na(median_with(13)), c(TRUE, FALSE))
  testthat::expect_equal(is.na(median_with(31)), c(TRUE, TRUE))
  testthat::expect_equal(is.na(median_with(0)), c(FALSE, FALSE))

  # A total of few answers
  out <- int_out("int_table_html", totals = TRUE, hide_median_if_n_below = 43)
  testthat::expect_true(all(is.na(out$Median)))
})

testthat::test_that("the box plots have no points for outliers unless asked for", {
  # Neither drawn nor hidden in the page
  n_points <- function(...) {
    svg <- girafe(int_out("int_plot_html", ...))$x$html
    lengths(regmatches(svg, gregexpr("<circle", svg)))
  }
  testthat::expect_equal(n_points(), 0)
  testthat::expect_equal(n_points(show_extremes = TRUE), 1)
})

testthat::test_that("a small group is a label with its mean, without a box and a violin", {
  p <- int_out("int_plot_html")
  box <- drawn_by(p, "GeomBoxplot")[[1]]
  testthat::expect_equal(nrow(box), 1)
  violin <- drawn_by(p, "GeomViolin")[[1]]
  testthat::expect_equal(as.numeric(unique(violin$x)), 2)
  lab <- labels_of(p)
  testthat::expect_setequal(lab$label, c("Mean: 16.50", "Median: 17.25"))
  testthat::expect_equal(lab$y[lab$label == "Mean: 16.50"], 16.5)

  # The large group has the colour it has next to a box of the small one
  all_boxes <- int_out("int_plot_html", hide_median_if_n_below = 0)
  testthat::expect_equal(nrow(drawn_by(all_boxes, "GeomBoxplot")[[1]]), 2)
  fill_at_2 <- function(d) unique(d$fill[d$x == 2])
  testthat::expect_equal(
    fill_at_2(violin),
    fill_at_2(drawn_by(all_boxes, "GeomViolin")[[1]])
  )
  testthat::expect_true(all(startsWith(labels_of(all_boxes)$label, "Median: ")))
})

testthat::test_that("the groups are in the same order in every panel", {
  # "small" is few for the second question only
  data <- int_data()
  data$q1 <- data$q2
  data <- rbind(data, data)
  data$q2[data$g == "small"][1:10] <- NA
  attr(data$q1, "label") <- "Years - First"
  attr(data$q2, "label") <- "Years - Second"
  for (inverse in c(FALSE, TRUE)) {
    p <- int_out("int_plot_html", data = data, dep = c("q1", "q2"), inverse = inverse)
    testthat::expect_equal(nrow(drawn_by(p, "GeomBoxplot")[[1]]), 3)
    built <- ggplot2::ggplot_build(p)
    limits <- lapply(built$layout$panel_scales_x, function(s) s$get_limits())
    for (panel in limits) testthat::expect_equal(panel, limits[[1]])
  }
})

testthat::test_that("only small groups give a plot of labels, without warnings", {
  small <- int_data()[31:42, ]
  small$g <- droplevels(small$g)
  testthat::expect_no_warning({
    p <- int_out("int_plot_html", data = small, dep = c("q1", "q2"), indep = NULL)
    built <- ggplot2::ggplot_build(p)
  })
  testthat::expect_length(drawn_by(p, "GeomBoxplot"), 0)
  testthat::expect_length(drawn_by(p, "GeomViolin"), 0)
  testthat::expect_equal(labels_of(p)$label, c("Mean: 16.50", "Mean: 26.50"))
  # The axis shows one standard deviation around the means, not the answers
  range <- built$layout$panel_scales_y[[1]]$range$range
  testthat::expect_equal(
    range,
    c(16.5 - stats::sd(11:22), 26.5 + stats::sd(21:32))
  )
  testthat::expect_s3_class(girafe(p), "girafe")

  # A panel without a box next to one with
  testthat::expect_no_warning(
    ggplot2::ggplot_build(int_out("int_plot_html", dep = c("q1", "q2"), inverse = TRUE))
  )
})

testthat::test_that("the tooltips leave out what is hidden", {
  tips <- tooltips_of(int_out("int_plot_html"))
  testthat::expect_setequal(
    tips,
    c(
      "M = 16.50, SD = 3.61\nN = 12 (valid), 1 (miss)",
      sprintf(
        "M = %.2f, SD = %.2f\nMedian = 17.25, MAD = %.2f\nIQR = 7.25\nN = 30 (valid), 0 (miss)",
        mean(int_data()$q1[1:30]),
        stats::sd(int_data()$q1[1:30]),
        stats::mad(int_data()$q1[1:30])
      )
    )
  )
  tips <- tooltips_of(
    int_out("int_plot_html", show_extremes = TRUE, hide_median_if_n_below = 0)
  )
  testthat::expect_true(all(grepl("Median = .*\nMin = .*, Max = ", tips)))
  testthat::expect_true(any(endsWith(tips, "Max = 99.00")))
})

testthat::test_that("templates of any text lose the hidden statistics", {
  stats <- data.frame(
    mean = c(1.5, 2.5), sd = 1, median = 3, mad = 4, iqr = 5,
    n_valid = c(30L, 5L), n_miss = 0L, min = 6, max = 7
  )
  hidden <- matrix(FALSE, 2, 9)
  hidden[, 8:9] <- TRUE
  hidden[2, 3:5] <- TRUE
  fill <- function(template) fill_stat_template(template, stats, hidden, digits = 1)

  testthat::expect_equal(
    fill("Snitt %.*f (%.*f), median %.*f, MAD %.*f\nIQR %.*f, N %d\nMangler %d, min %.*f\nMaks %.*f"),
    c("Snitt 1.5 (1.0), median 3.0, MAD 4.0\nIQR 5.0, N 30\nMangler 0", "Snitt 2.5 (1.0)\nN 5\nMangler 0")
  )
  # Shown and hidden statistics in one part
  testthat::expect_equal(fill("M %.*f (%.*f) / %.*f"), c("M 1.5 (1.0) / 3.0", "M 2.5 (1.0) / -"))
  # A percent sign, fewer statistics, and none
  testthat::expect_equal(fill("100%% av %.*f"), c("100% av 1.5", "100% av 2.5"))
  testthat::expect_equal(fill("Ingen tall"), rep("Ingen tall", 2))
  # Arguments by number
  testthat::expect_equal(
    suppressWarnings(fill("%2$.1f / %6$.1f")),
    c("1.5 / 3.0", "2.5 / NA")
  )
})

testthat::test_that("the download of the figure follows the table", {
  download <- attr(int_out("int_plot_html")$data, "saros_download")
  testthat::expect_false(any(c("Min", "Max") %in% names(download)))
  testthat::expect_equal(is.na(download$Median), c(TRUE, FALSE))
})

testthat::test_that("the Word figure is the same plot", {
  testthat::expect_equal(
    ggplot2::ggplot_build(int_out("int_plot_docx"))$data,
    ggplot2::ggplot_build(int_out("int_plot_html"))$data
  )
})

testthat::test_that("the arguments are checked, and can be set for a report", {
  testthat::expect_error(int_out("int_table_html", show_extremes = "yes"), "show_extremes")
  testthat::expect_error(
    int_out("int_table_html", hide_median_if_n_below = -1),
    "hide_median_if_n_below"
  )
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    list(show_extremes = TRUE, hide_median_if_n_below = 0),
    fn_name = "makeme",
    quiet = TRUE
  )
  out <- int_out("int_table_html")
  testthat::expect_true("Max" %in% names(out))
  testthat::expect_false(anyNA(out$Median))
})

testthat::test_that("the label with the mean is translated", {
  p <- int_out("int_plot_html", translations = list(int_plot_label_mean = "Snitt %.*f"))
  testthat::expect_true("Snitt 16.50" %in% labels_of(p)$label)
  withr::defer({
    for (fn in c("makeme", "make_link", "txt_from_cat_mesos_plots")) {
      global_settings_reset(fn_name = fn, quiet = TRUE)
    }
  })
  global_settings_set_language("nb", quiet = TRUE)
  testthat::expect_true("Gjennomsnitt: 16.50" %in% labels_of(int_out("int_plot_html"))$label)
})
