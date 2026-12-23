# #516: the rules on categories and cells do not apply to numeric questions,
# and the hide log has the settings of the rules in each call.

numbers <- function() {
  data.frame(
    num = c(1.5, 2.5, 3.5, 4.5, 5.5, 6.5),
    int = 1:6,
    same = rep(2, 6),
    cat = factor(c("a", "a", "a", "b", "b", "c")),
    g = factor(c("m", "m", "m", "f", "f", "f"))
  )
}

testthat::test_that("thresholds on categories and cells do not hide numeric questions", {
  d <- numbers()
  dep <- c("num", "int", "cat")
  testthat::expect_equal(
    keep_cols(d, dep, hide_for_crowd_if_category_n_below = 3)$kept_vars,
    c("num", "int")
  )
  out <- keep_cols(d, dep, indep = "g", hide_for_crowd_if_cell_n_below = 3)
  testthat::expect_equal(out$kept_vars, c("num", "int"))
  testthat::expect_equal(out$hidden$variable, "cat")

  # The other rules still apply to them
  testthat::expect_equal(
    keep_cols(d, dep, hide_for_crowd_if_valid_n_below = 7)$omitted_vars,
    dep
  )
  testthat::expect_equal(
    keep_cols(d, c("num", "same"), hide_for_crowd_if_category_k_below = 2)$omitted_vars,
    "same"
  )
  # As does the need for a cell to show
  d$none <- factor(rep(NA, 6), levels = "x")
  testthat::expect_equal(keep_cols(d, "num", indep = "none")$omitted_vars, "num")
})

testthat::test_that("a threshold for the whole report keeps the interval outputs", {
  thresholds <- list(
    hide_for_crowd_if_category_n_below = 3,
    hide_for_crowd_if_cell_n_below = 3
  )
  for (type in c("int_table_html", "int_plot_html", "int_plot_docx")) {
    call <- list(data = ex_survey, dep = "c_1", indep = "x1_sex", type = type)
    with_thresholds <- do.call(makeme, c(call, thresholds))
    without <- do.call(makeme, call)
    # The data of a plot: its layers keep the arguments of the call
    if (inherits(without, "ggplot")) {
      testthat::expect_s3_class(with_thresholds, "ggplot")
      with_thresholds <- with_thresholds$data
      without <- without$data
    }
    testthat::expect_gt(nrow(without), 0)
    testthat::expect_equal(with_thresholds, without, info = type)
  }
})

testthat::test_that("a table that lists numeric values still follows the rules", {
  out <- do.call(
    makeme,
    list(
      data = ex_survey,
      dep = "c_1",
      type = "chr_table_html",
      hide_for_crowd_if_category_n_below = 3
    )
  )
  testthat::expect_equal(nrow(out), 0)
})

local_document <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(
    QUARTO_PROJECT_DIR = dir,
    QUARTO_DOCUMENT_PATH = dir,
    QUARTO_DOCUMENT_FILE = "index.qmd",
    QUARTO_EXECUTE_INFO = "render-1",
    QUARTO_PROFILE = "",
    .local_envir = env
  )
  file.path(dir, "log")
}

testthat::test_that("the log has the settings of the rules, also when nothing is hidden", {
  folder <- local_document()
  call <- function(...) {
    makeme(
      data = ex_survey,
      dep = b_1:b_3,
      type = "cat_table_html",
      crowd = c("target", "others"),
      mesos_var = "f_uni",
      mesos_group = "Uni of A",
      hide_log = "log",
      ...
    )
  }
  call()
  testthat::expect_equal(nrow(read_hide_log(folder)), 0)
  testthat::expect_setequal(
    list.files(folder),
    c("index.csv", "index.hide-settings.csv")
  )
  settings <- read_hide_log(folder, what = "settings")
  testthat::expect_equal(nrow(settings), 1)
  testthat::expect_equal(
    names(settings),
    c(
      "document", "chunk", "type", "mesos_var", "mesos_group", "crowd",
      hide_log_setting_args()
    )
  )
  testthat::expect_equal(settings$document, "index.qmd")
  testthat::expect_equal(settings$type, "cat_table_html")
  testthat::expect_equal(settings$mesos_group, "Uni of A")
  testthat::expect_equal(settings$crowd, "target, others")
  # The defaults
  testthat::expect_equal(settings$hide_for_crowd_if_valid_n_below, "0")
  testthat::expect_equal(settings$hide_for_crowd_if_category_k_below, "2")
  testthat::expect_true(is.na(settings$hide_for_all_crowds_if_hidden_for_crowd))

  # The same settings are not written twice, and others are added
  call()
  call(
    hide_for_crowd_if_valid_n_below = c(b_1 = 100, 10),
    hide_for_crowd_if_valid_prop_below = 0.5,
    hide_prop_denominator = data.frame(f_uni = unique(ex_survey$f_uni), size = 100),
    hide_for_all_crowds_if_hidden_for_crowd = "target",
    categories_treated_as_na = c("x", "y"),
    hide_log_columns = list(cycle = "2025")
  )
  settings <- read_hide_log(folder, what = "settings")
  testthat::expect_equal(nrow(settings), 2)
  testthat::expect_equal(
    settings$hide_for_crowd_if_valid_n_below[2],
    "b_1 = 100, 10"
  )
  testthat::expect_equal(settings$hide_for_crowd_if_valid_prop_below[2], "0.5")
  testthat::expect_equal(settings$hide_prop_denominator[2], "data frame")
  testthat::expect_equal(settings$hide_for_all_crowds_if_hidden_for_crowd[2], "target")
  testthat::expect_equal(settings$categories_treated_as_na[2], "x, y")
  testthat::expect_equal(settings$cycle, c(NA, "2025"))
  # The questions hidden are read without the settings
  testthat::expect_equal(unique(read_hide_log(folder)$variable), "b_1")

  # A new render starts the settings again
  withr::local_envvar(QUARTO_EXECUTE_INFO = "render-2")
  call()
  testthat::expect_equal(nrow(read_hide_log(folder, what = "settings")), 1)
})

testthat::test_that("the settings are those of global_settings_set()", {
  folder <- local_document()
  withr::defer(global_settings_reset("makeme", quiet = TRUE))
  global_settings_set(
    new = list(hide_for_crowd_if_valid_n_below = 10, hide_log = "log"),
    fn_name = "makeme",
    quiet = TRUE
  )
  makeme(
    data = ex_survey,
    dep = b_1:b_2,
    type = "cat_table_html",
    data_label_decimal_symbol = ",",
    hide_for_crowd_if_valid_prop_below = 0.25
  )
  settings <- read_hide_log(folder, what = "settings")
  testthat::expect_equal(settings$hide_for_crowd_if_valid_n_below, "10")
  testthat::expect_equal(settings$hide_for_crowd_if_valid_prop_below, "0.25")
  testthat::expect_true(is.na(settings$mesos_var))
})

testthat::test_that("read_hide_log(what = ) is checked, and an empty folder has no settings", {
  folder <- withr::local_tempdir()
  out <- read_hide_log(folder, what = "settings")
  testthat::expect_equal(nrow(out), 0)
  testthat::expect_true(all(hide_log_setting_args() %in% names(out)))
  testthat::expect_error(read_hide_log(folder, what = "x"), "what")
  # A column of your own cannot take the name of a setting
  testthat::expect_false(is_hide_log_columns(list(hide_prop_numerator = "x")))
})
