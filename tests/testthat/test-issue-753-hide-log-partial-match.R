# makeme() took hide_log as set when only hide_log_columns was given. A NULL
# setting is left out of the arguments, and `args$hide_log` matched
# `hide_log_columns` partially, so a render wrote a log to a folder named
# after the value of hide_log_columns, here `2025/` (#753).

call_753 <- function(...) {
  makeme(
    ex_survey,
    dep = b_1:b_3,
    type = "cat_table_html",
    crowd = "target",
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    hide_for_crowd_if_valid_n_below = c(b_1 = 100, 10),
    ...
  )
}

# A render of report.qmd in a project of its own
local_render_753 <- function(env = parent.frame()) {
  project <- withr::local_tempdir(.local_envir = env)
  local_mocked_bindings(
    hide_log_place = function() {
      list(
        project_dir = project,
        document = "report.qmd",
        chunk = "chunk-753",
        render = "render-753"
      )
    },
    .env = env
  )
  project
}

test_that("hide_log_columns without hide_log writes no log (#753)", {
  project <- local_render_753()
  call_753(hide_log_columns = list(cycle = "2025"))
  expect_equal(list.files(project, recursive = TRUE, all.files = TRUE), character())
})

test_that("hide_log with hide_log_columns writes the log to hide_log (#753)", {
  project <- local_render_753()
  call_753(hide_log = "logs", hide_log_columns = list(cycle = "2025"))
  expect_setequal(
    list.files(project, recursive = TRUE),
    c("logs/report.csv", "logs/report.hide-settings.csv")
  )
  log <- read_hide_log(file.path(project, "logs"))
  expect_equal(log$variable, "b_1")
  expect_equal(unique(log$cycle), "2025")
})
