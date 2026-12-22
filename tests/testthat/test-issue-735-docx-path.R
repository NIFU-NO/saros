# makeme(path = ) was ignored without a message unless docx_return_object
# was FALSE. Both became `docx_path`: NULL returns the chart or table, a path
# also writes it to a Word document (#735).

test_that("path and docx_return_object stop and point to docx_path (#735)", {
  calls <- list(
    list(path = "x.docx"),
    list(docx_return_object = FALSE),
    list(docx_return_object = TRUE, path = "x.docx")
  )
  for (extra in calls) {
    err <- expect_error(
      do.call(
        makeme,
        c(list(data = ex_survey, dep = "b_1", type = "cat_plot_docx"), extra)
      ),
      class = "rlang_error"
    )
    msg <- cli::ansi_strip(conditionMessage(err))
    for (arg in names(extra)) {
      expect_match(msg, paste0("`", arg, "`"), fixed = TRUE)
    }
    expect_match(msg, "`docx_path` replaced", fixed = TRUE)
    expect_match(msg, 'pak::pak("NIFU-NO/saros@v1")', fixed = TRUE)
  }
  # Also for the types that never read them
  expect_error(
    makeme(ex_survey, dep = b_1, path = "x.docx"),
    "`docx_path` replaced"
  )
})

test_that("a removed argument set with global_settings_set() stops (#735)", {
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(list(docx_return_object = TRUE), quiet = TRUE)
  err <- expect_error(makeme(ex_survey, dep = b_1), class = "rlang_error")
  msg <- cli::ansi_strip(conditionMessage(err))
  expect_match(msg, "`docx_return_object` is not an argument", fixed = TRUE)
  expect_match(msg, "set with `global_settings_set()`", fixed = TRUE)
  global_settings_set(
    list(docx_return_object = NULL),
    quiet = TRUE,
    null_deletes = TRUE
  )
  expect_no_error(makeme(ex_survey, dep = b_1))
})

test_that("docx_path writes the Word document and returns the object (#735)", {
  for (type in c("cat_plot_docx", "int_plot_docx", "cat_table_docx")) {
    dep <- if (type == "int_plot_docx") c("c_1", "c_2") else c("b_1", "b_2")
    args <- list(data = ex_survey, dep = dep, type = type)
    path <- withr::local_tempfile(fileext = ".docx")
    out <- do.call(makeme, c(args, list(docx_path = path)))
    expect_true(file.exists(path), info = type)
    expect_equal(class(out), class(do.call(makeme, args)), info = type)
  }
})

test_that("makeme() returns the output invisibly when it writes it (#735)", {
  path <- withr::local_tempfile(fileext = ".docx")
  expect_invisible(
    makeme(ex_survey, dep = b_1:b_2, type = "cat_plot_docx", docx_path = path)
  )
  expect_invisible(makeme(
    ex_survey,
    dep = b_1:b_2,
    type = "cat_plot_docx",
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    docx_path = path
  ))
  expect_visible(makeme(ex_survey, dep = b_1:b_2, type = "cat_plot_docx"))
  expect_visible(
    makeme(ex_survey, dep = b_1:b_2, type = "cat_table_html", docx_path = path)
  )
})

test_that("with several crowds, each crowd gets a document of its own (#735)", {
  folder <- withr::local_tempdir()
  out <- makeme(
    ex_survey,
    dep = b_1:b_3,
    type = "cat_plot_docx",
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    docx_path = file.path(folder, "report.docx")
  )
  expect_length(out, 2)
  expect_true(all(vapply(out, inherits, logical(1), "ms_chart")))
  expect_setequal(
    list.files(folder),
    c("report_target.docx", "report_others.docx")
  )
  # One crowd writes the path as given
  path <- file.path(folder, "one.docx")
  makeme(ex_survey, dep = b_1:b_3, type = "cat_plot_docx", docx_path = path)
  expect_true(file.exists(path))
})

test_that("the other types do not write docx_path (#735)", {
  path <- withr::local_tempfile(fileext = ".docx")
  out <- makeme(ex_survey, dep = b_1:b_3, type = "cat_table_html", docx_path = path)
  expect_s3_class(out, "data.frame")
  expect_false(file.exists(path))
})

test_that("docx_path must be a string (#735)", {
  expect_error(
    makeme(ex_survey, dep = b_1, type = "cat_plot_docx", docx_path = 5),
    "`docx_path`"
  )
})

test_that("docx_crowd_path() puts the crowd before the extension (#735)", {
  expect_equal(docx_crowd_path("out/report.docx", "target"), "out/report_target.docx")
  expect_equal(docx_crowd_path("report", "others"), "report_others")
})
