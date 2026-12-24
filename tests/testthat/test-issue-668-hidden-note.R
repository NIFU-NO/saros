# makeme(record_hidden = TRUE) records the dependent variables each crowd does
# not show, and hidden_note() turns the record into a note (#668).

mesos <- function(data = saros::ex_survey, ..., type = "cat_table_html",
                  crowd = c("target", "others")) {
  makeme(
    data = data, dep = c(b_1, b_2, b_3), type = type, crowd = crowd,
    mesos_var = "f_uni", mesos_group = "Uni of A", ...
  )
}
# b_1 has no answers in the target group, so it is hidden for the target, and
# for the others since #622.
b_1_missing <- function() {
  d <- saros::ex_survey
  d$b_1[d$f_uni == "Uni of A"] <- NA
  d
}
defaults <- eval(formals(makeme)$translations)

test_that("without record_hidden the result is exactly as before", {
  expect_identical(mesos(), mesos(record_hidden = FALSE))
  expect_null(attr(mesos(), "saros_hidden"))
  expect_null(attr(mesos()[[1]], "saros_hidden"))
  expect_null(attr(mesos()[[1]], "saros_dep_shown"))
})

test_that("with record_hidden the result differs only by its record", {
  for (d in list(saros::ex_survey, b_1_missing())) {
    with_record <- suppressWarnings(mesos(data = d, record_hidden = TRUE))
    without <- suppressWarnings(mesos(data = d))
    expect_false(is.null(attr(with_record, "saros_hidden")))
    attr(with_record, "saros_hidden") <- NULL
    expect_identical(with_record, without)
  }
  plot_with <- mesos(type = "cat_plot_html", crowd = "target", record_hidden = TRUE)
  plot_without <- mesos(type = "cat_plot_html", crowd = "target")
  expect_s3_class(plot_with, "ggplot")
  expect_identical(plot_with$data, plot_without$data)
})

test_that("a note when nothing is shown", {
  out <- mesos(hide_for_crowd_if_valid_n_below = 1000, record_hidden = TRUE)
  # Positive control: nothing is shown at all.
  expect_s3_class(out, "data.frame")
  expect_identical(nrow(out), 0L)
  expect_identical(hidden_note(out), defaults$hidden_note)
  expect_identical(hidden_note(out, crowd = "target"), defaults$hidden_note)
  expect_identical(hidden_note(out, crowd = "Others"), defaults$hidden_note)
})

test_that("a line naming the questions not shown, when some are", {
  out <- suppressWarnings(mesos(data = b_1_missing(), record_hidden = TRUE, table_main_question_as_header = FALSE))
  # Positive control: both crowds are shown, without Beijing (b_1).
  expect_named(out, c("Target", "Others"))
  expect_false(any(grepl("Beijing", out$Target$.variable_label)))
  expect_true(any(grepl("Brussels", out$Target$.variable_label)))

  line <- paste0(defaults$hidden_note_some_prefix, "Beijing", defaults$hidden_note_some_suffix)
  expect_identical(hidden_note(out), line)
  expect_identical(hidden_note(out, crowd = "target"), line)
  expect_identical(hidden_note(out, crowd = "Others"), line)
  expect_false(grepl("[0-9]", hidden_note(out)))
})

test_that("an empty string when everything is shown", {
  out <- mesos(record_hidden = TRUE)
  expect_named(out, c("Target", "Others"))
  expect_identical(hidden_note(out), "")
  expect_identical(hidden_note(out, crowd = "target"), "")
})

test_that("a crowd on its own, and a plot, carry the record too", {
  plot <- suppressWarnings(mesos(
    data = b_1_missing(), type = "cat_plot_html", crowd = "target",
    record_hidden = TRUE
  ))
  expect_s3_class(plot, "ggplot")
  expect_false("b_1" %in% plot$data$.variable_name)
  expect_identical(
    hidden_note(plot),
    paste0(defaults$hidden_note_some_prefix, "Beijing", defaults$hidden_note_some_suffix)
  )
})

test_that("with NULL, the note is about what no crowd shows", {
  # The target shows nothing, everyone shows everything.
  out <- mesos(
    crowd = c("target", "all"), hide_for_crowd_if_valid_n_below = 100,
    record_hidden = TRUE
  )
  expect_named(out, "All")
  expect_identical(hidden_note(out), "")
  expect_identical(hidden_note(out, crowd = "target"), defaults$hidden_note)
  expect_identical(hidden_note(out, crowd = "All"), "")
})

test_that("the texts follow translations, in the call and set globally", {
  out <- mesos(
    hide_for_crowd_if_valid_n_below = 1000, record_hidden = TRUE,
    translations = list(hidden_note = "Ikke vist.")
  )
  expect_identical(hidden_note(out), "Ikke vist.")

  withr::defer(global_settings_reset(fn_name = "makeme"))
  global_settings_set(
    new = list(translations = list(
      hidden_note_some_prefix = "Ikke vist: ",
      hidden_note_some_suffix = "!"
    )),
    fn_name = "makeme", quiet = TRUE
  )
  out <- suppressWarnings(mesos(data = b_1_missing(), record_hidden = TRUE))
  expect_identical(hidden_note(out), "Ikke vist: Beijing!")
})

test_that("a question without a label is named by its variable", {
  d <- b_1_missing()
  attr(d$b_1, "label") <- NULL
  out <- suppressWarnings(mesos(data = d, record_hidden = TRUE))
  expect_identical(
    hidden_note(out),
    paste0(defaults$hidden_note_some_prefix, "b_1", defaults$hidden_note_some_suffix)
  )
})

test_that("hidden_note() stops without a record or with a crowd not asked for", {
  expect_error(hidden_note(mesos()), "record_hidden = TRUE")
  expect_error(hidden_note(data.frame()), "record_hidden = TRUE")
  out <- mesos(record_hidden = TRUE)
  expect_error(hidden_note(out, crowd = "all"), "must be one of the crowds")
  expect_error(hidden_note(out, crowd = c("target", "others")), "must be one of the crowds")
})

test_that("record_hidden is validated", {
  expect_error(mesos(record_hidden = "yes"), "record_hidden")
  expect_error(mesos(record_hidden = NA), "record_hidden")
})
