# #665: makeme(hide_log = ) writes, for each rendered document, a CSV file
# with a row for each question and crowd that the hide rules hide, and why.
# A render is simulated with the environment variables that Quarto sets.

local_render <- function(
  project_dir,
  document = "index.qmd",
  render = "render-1",
  env = parent.frame()
) {
  doc_dir <- dirname(file.path(project_dir, document))
  withr::local_envvar(
    QUARTO_PROJECT_DIR = project_dir,
    QUARTO_DOCUMENT_PATH = doc_dir,
    QUARTO_DOCUMENT_FILE = basename(document),
    QUARTO_EXECUTE_INFO = render,
    QUARTO_PROFILE = "",
    .local_envir = env
  )
}

local_project <- function(quarto_yml = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  if (!is.null(quarto_yml)) {
    writeLines(quarto_yml, file.path(dir, "_quarto.yml"))
  }
  dir
}

uni_a <- function(...) {
  makeme(
    data = ex_survey,
    dep = b_1:b_3,
    indep = x1_sex,
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    ...
  )
}

testthat::test_that("keep_cols() records the first rule that hides a variable, its threshold and the value", {
  d <- data.frame(
    q1 = factor(c("a", "a", "b", NA, "c")),
    q2 = factor(c("x", "x", "x", "x", NA)),
    q3 = factor(c(NA, NA, NA, NA, NA), levels = "x"),
    g = c("m", "m", "f", "f", "f")
  )
  reasons <- function(...) {
    keep_cols(data = d, dep = c("q1", "q2", "q3"), ...)$hidden
  }

  out <- reasons(hide_for_crowd_if_valid_n_below = 5)
  testthat::expect_equal(out$variable, c("q1", "q2", "q3"))
  testthat::expect_equal(
    out$rule,
    c("hide_for_crowd_if_valid_n_below", "hide_for_crowd_if_valid_n_below", "no_valid_answers")
  )
  testthat::expect_equal(out$threshold, c(5, 5, NA))
  testthat::expect_equal(out$value, c(4, 4, 0))

  out <- reasons(hide_for_crowd_if_category_k_below = 2)
  testthat::expect_equal(out$variable, c("q2", "q3"))
  testthat::expect_equal(out$rule[1], "hide_for_crowd_if_category_k_below")
  testthat::expect_equal(c(out$threshold[1], out$value[1]), c(2, 1))

  out <- reasons(hide_for_crowd_if_category_n_below = 2)
  testthat::expect_equal(out$variable, c("q1", "q3"))
  testthat::expect_equal(out$rule[1], "hide_for_crowd_if_category_n_below")
  testthat::expect_equal(c(out$threshold[1], out$value[1]), c(2, 1))

  # The smallest cell of q1 by g is 1 (b-f and c-f); q2 has 2 (x-m)
  out <- keep_cols(
    data = d,
    dep = c("q1", "q2"),
    indep = "g",
    hide_for_crowd_if_cell_n_below = 2
  )$hidden
  testthat::expect_equal(out$variable, "q1")
  testthat::expect_equal(out$rule, "hide_for_crowd_if_cell_n_below")
  testthat::expect_equal(c(out$threshold, out$value), c(2, 1))

  # Per-question thresholds (#662) give each variable its own threshold
  out <- reasons(hide_for_crowd_if_valid_n_below = c(q1 = 5, 3))
  testthat::expect_equal(out$variable, c("q1", "q3"))
  testthat::expect_equal(out$threshold, c(5, NA))

  # Nothing hidden, no rows
  testthat::expect_equal(nrow(keep_cols(data = d, dep = "q1")$hidden), 0)
})

testthat::test_that("a render writes one row for each hidden question and crowd", {
  project <- local_project()
  local_render(project)
  out <- uni_a(
    hide_for_crowd_if_valid_n_below = 90,
    hide_log = "log",
    hide_log_columns = list(cycle = "2025", report_version = 2)
  )

  file <- file.path(project, "log", "index.csv")
  testthat::expect_true(file.exists(file))
  log <- read_hide_log(file.path(project, "log"))
  testthat::expect_equal(
    names(log),
    c(
      "document", "chunk", "variable", "label", "mesos_var", "mesos_group",
      "crowd", "rule", "threshold", "value", "cycle", "report_version"
    )
  )
  testthat::expect_equal(nrow(log), 6)
  testthat::expect_equal(unique(log$document), "index.qmd")
  testthat::expect_true(all(is.na(log$chunk)))
  testthat::expect_equal(log$variable, rep(c("b_1", "b_2", "b_3"), 2))
  testthat::expect_equal(
    log$label[1],
    attr(ex_survey$b_1, "label")
  )
  testthat::expect_equal(unique(log$mesos_var), "f_uni")
  testthat::expect_equal(unique(log$mesos_group), "Uni of A")
  testthat::expect_equal(log$crowd, rep(c("target", "others"), each = 3))
  testthat::expect_equal(
    log$rule,
    rep(c("hide_for_crowd_if_valid_n_below", "others_follow_target"), each = 3)
  )
  n_target <- sum(ex_survey$f_uni == "Uni of A" & !is.na(ex_survey$b_1))
  testthat::expect_equal(log$threshold, c(90, 90, 90, NA, NA, NA))
  testthat::expect_equal(log$value[1], n_target)
  testthat::expect_true(all(is.na(log$value[4:6])))
  testthat::expect_equal(unique(log$cycle), "2025")
  testthat::expect_equal(unique(log$report_version), "2")

  # The log does not change the output
  testthat::expect_identical(
    out,
    uni_a(hide_for_crowd_if_valid_n_below = 90)
  )
})

testthat::test_that("the first call of a render replaces the file, and no row is written twice", {
  project <- local_project()
  folder <- file.path(project, "log")
  local_render(project, render = "render-1")
  uni_a(hide_for_crowd_if_valid_n_below = 90, hide_log = folder)
  uni_a(hide_for_crowd_if_valid_n_below = 90, hide_log = folder)
  testthat::expect_equal(nrow(read_hide_log(folder)), 6)
  # A later call of the same render adds its rows
  makeme(
    data = ex_survey,
    dep = c_1:c_2,
    indep = x1_sex,
    type = "int_table_html",
    hide_for_crowd_if_valid_n_below = 1000,
    hide_log = folder
  )
  log <- read_hide_log(folder)
  testthat::expect_equal(nrow(log), 8)
  testthat::expect_equal(log$variable[7:8], c("c_1", "c_2"))
  testthat::expect_equal(log$crowd[7:8], c("all", "all"))
  testthat::expect_true(all(is.na(log$mesos_group[7:8])))

  # A new render starts the file again: here it hides nothing, so the file
  # has no rows
  withr::local_envvar(QUARTO_EXECUTE_INFO = "render-2")
  uni_a(hide_log = folder)
  testthat::expect_equal(nrow(read_hide_log(folder)), 0)
  testthat::expect_true(file.exists(file.path(folder, "index.csv")))
})

testthat::test_that("each document has its own file, in the folders of the project", {
  project <- local_project()
  folder <- file.path(project, "log")
  dir.create(file.path(project, "units", "a"), recursive = TRUE)
  local({
    local_render(project, document = "units/a/page.qmd")
    uni_a(hide_for_crowd_if_valid_n_below = 90, hide_log = "log")
  })
  local({
    local_render(project, document = "index.qmd")
    uni_a(hide_for_crowd_if_valid_n_below = 90, hide_log = "log")
  })
  testthat::expect_true(file.exists(file.path(folder, "units", "a", "page.csv")))
  testthat::expect_true(file.exists(file.path(folder, "index.csv")))
  log <- read_hide_log(folder)
  testthat::expect_setequal(unique(log$document), c("index.qmd", "units/a/page.qmd"))
  testthat::expect_equal(nrow(log), 12)
})

testthat::test_that("hide_for_all_crowds_if_hidden_for_crowd is the rule for the crowds it hides for", {
  project <- local_project()
  local_render(project)
  makeme(
    data = ex_survey,
    dep = b_1:b_2,
    crowd = c("target", "all"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    hide_for_crowd_if_valid_n_below = c(b_1 = 90, 0),
    hide_for_all_crowds_if_hidden_for_crowd = "target",
    hide_log = "log"
  )
  log <- read_hide_log(file.path(project, "log"))
  testthat::expect_equal(log$variable, c("b_1", "b_1"))
  testthat::expect_equal(log$crowd, c("target", "all"))
  testthat::expect_equal(
    log$rule,
    c("hide_for_crowd_if_valid_n_below", "hide_for_all_crowds_if_hidden_for_crowd")
  )
})

testthat::test_that("the log is not written inside the output folder of the project", {
  website <- local_project(c("project:", "  type: website  # a comment", "", "website:", "  title: x"))
  local({
    local_render(website)
    testthat::expect_error(
      uni_a(hide_for_crowd_if_valid_n_below = 90, hide_log = "_site/log"),
      "must not be inside the output folder"
    )
    # Paths have no case on Windows only
    if (.Platform$OS.type == "windows") {
      testthat::expect_error(
        uni_a(hide_for_crowd_if_valid_n_below = 90, hide_log = file.path(website, "_SITE")),
        "must not be inside the output folder"
      )
    }
    testthat::expect_false(dir.exists(file.path(website, "_site")))
    # Next to it is fine
    uni_a(hide_for_crowd_if_valid_n_below = 90, hide_log = "_site_log")
    testthat::expect_true(dir.exists(file.path(website, "_site_log")))
  })

  output_dir <- local_project(c("project:", "  type: book", "  output-dir: \"docs\""))
  local({
    local_render(output_dir)
    testthat::expect_error(
      uni_a(hide_log = "docs/log"),
      "must not be inside the output folder"
    )
    # The book's default output folder is not used when output-dir is set
    uni_a(hide_log = "_book/log")
    testthat::expect_true(dir.exists(file.path(output_dir, "_book", "log")))
  })

  # A project that renders next to its sources has no output folder
  plain <- local_project(c("project:", "  title: x"))
  local({
    local_render(plain)
    uni_a(hide_log = "log")
    testthat::expect_true(dir.exists(file.path(plain, "log")))
  })
})

testthat::test_that("the output folder is read from the project key of _quarto.yml", {
  testthat::expect_equal(
    quarto_project_fields(c(
      "project:",
      "  type: website",
      "  output-dir: '_out' # here",
      "  render:",
      "    - type: nothing",
      "website:",
      "  output-dir: no"
    )),
    list(output_dir = "_out", type = "website")
  )
  testthat::expect_equal(quarto_project_fields(c("format: html")), list())
  testthat::expect_equal(
    quarto_project_fields(c("project:", "    type: book")),
    list(output_dir = NULL, type = "book")
  )
})

testthat::test_that("at the console the log is not written", {
  withr::local_envvar(QUARTO_DOCUMENT_FILE = NA, QUARTO_PROJECT_DIR = NA)
  withr::local_options(knitr.in.progress = NULL, rlib_message_verbosity = "verbose")
  folder <- withr::local_tempdir()
  testthat::expect_message(
    uni_a(hide_for_crowd_if_valid_n_below = 90, hide_log = folder),
    "only written when a document is rendered"
  )
  testthat::expect_length(list.files(folder), 0)
})

testthat::test_that("the file is UTF-8 with a byte order mark, and the separator follows the decimal mark", {
  project <- local_project()
  local_render(project)
  data <- ex_survey
  attr(data$b_1, "label") <- "Hvor godt liker du deg i - Troms\u00f8"
  makeme(
    data = data,
    dep = b_1,
    hide_for_crowd_if_valid_n_below = 1000,
    data_label_decimal_symbol = ",",
    hide_log = "log"
  )
  file <- file.path(project, "log", "index.csv")
  testthat::expect_equal(
    readBin(file, "raw", n = 3),
    as.raw(c(0xef, 0xbb, 0xbf))
  )
  header <- readLines(file, n = 1, encoding = "UTF-8")
  testthat::expect_match(header, "\"document\";\"chunk\"", fixed = TRUE)
  log <- read_hide_log(file.path(project, "log"))
  testthat::expect_equal(log$label, "Hvor godt liker du deg i - Troms\u00f8")
  testthat::expect_equal(log$threshold, 1000)
  testthat::expect_true(is.numeric(log$value))
})

testthat::test_that("hide_log and hide_log_columns are validated", {
  testthat::expect_error(uni_a(hide_log = 1), "hide_log")
  testthat::expect_error(uni_a(hide_log = c("a", "b")), "hide_log")
  for (bad in list(
    list("2025"),
    list(cycle = c("2024", "2025")),
    list(crowd = "x"),
    list(cycle = list("2025")),
    list(cycle = "a", cycle = "b")
  )) {
    testthat::expect_error(uni_a(hide_log_columns = bad), "hide_log_columns")
  }
  testthat::expect_no_error(is_hide_log_columns(c(cycle = "2025")))
  testthat::expect_true(is_hide_log_columns(c(cycle = "2025")))
})

testthat::test_that("read_hide_log() reads an empty folder, and stops for a missing one", {
  folder <- withr::local_tempdir()
  log <- read_hide_log(folder)
  testthat::expect_equal(nrow(log), 0)
  testthat::expect_equal(names(log), hide_log_standard_columns)
  testthat::expect_error(read_hide_log(file.path(folder, "nope")), "no folder")
  testthat::expect_error(read_hide_log(NULL), "single string")
})
