# The tooltip of cat_plot_html, the label and tooltip of int_plot_html, the
# headings of int_table_html and the heading of the column of the questions
# were fixed in English. They are now in `translations`, with the English
# texts as defaults, and global_settings_set_language() sets every text for
# the reader in one go (#666).

english_tooltip <- c(
  "Category:",
  "Dependent:",
  "Independent group(s):",
  "Percentage:",
  "n (cell):",
  "N (per independent var; valid):",
  "N (total; valid):"
)

layer_labels <- function(p) {
  unlist(lapply(p$layers, function(l) {
    if (is.data.frame(l$data) && ".label" %in% names(l$data)) l$data$.label
  }))
}

testthat::test_that("the defaults are the English texts as before", {
  p <- makeme(ex_survey, dep = b_1:b_2, indep = x1_sex)
  for (heading in english_tooltip) {
    testthat::expect_true(
      all(grepl(heading, p$data$.tooltip, fixed = TRUE)),
      info = heading
    )
  }
  testthat::expect_true(all(grepl(
    "Dependent variable name: b_",
    p$data$.onclick,
    fixed = TRUE
  )))

  tab <- makeme(ex_survey, dep = c_1:c_2, indep = x1_sex, type = "int_table_html", show_extremes = TRUE)
  testthat::expect_equal(
    names(tab),
    c("How many years of experience do you have in", "Gender", "N", "N_valid", "N_missing", "Mean", "SD", "Median", "MAD", "IQR", "Min", "Max")
  )
  cat_tab <- makeme(ex_survey, dep = b_1:b_2, type = "cat_table_html")
  testthat::expect_equal(names(cat_tab)[1], "How much do you like living in")

  pi <- makeme(ex_survey, dep = c_1:c_2, type = "int_plot_html")
  testthat::expect_true(all(startsWith(layer_labels(pi), "Median: ")))
})

testthat::test_that("translations change the tooltip and the text shown on click", {
  tr <- list(
    tooltip_category = "Kategori",
    tooltip_dependent = "Sp\u00f8rsm\u00e5l",
    tooltip_independent = "Grupper",
    tooltip_percentage = "Prosent",
    tooltip_n_cell = "n (celle)",
    tooltip_n_indep_group = "N (gruppe)",
    tooltip_n_dep = "N (totalt)",
    onclick_dep_name = "Variabel",
    onclick_indep_name = "Gruppevariabel"
  )
  p <- makeme(ex_survey, dep = b_1:b_2, indep = x1_sex, translations = tr)
  for (heading in english_tooltip) {
    testthat::expect_false(
      any(grepl(heading, p$data$.tooltip, fixed = TRUE)),
      info = heading
    )
  }
  testthat::expect_true(all(grepl("Kategori: <b>", p$data$.tooltip, fixed = TRUE)))
  testthat::expect_true(all(grepl("N (gruppe): <b>", p$data$.tooltip, fixed = TRUE)))
  testthat::expect_true(all(grepl("Variabel: b_", p$data$.onclick, fixed = TRUE)))
  testthat::expect_true(all(grepl("Gruppevariabel: x1_sex", p$data$.onclick, fixed = TRUE)))

  # Braces are printed, not evaluated, and a double quote cannot end the
  # alert() of the text shown on click
  p <- makeme(
    ex_survey,
    dep = b_1:b_2,
    translations = list(tooltip_category = 'Kat {x} "y"')
  )
  testthat::expect_true(all(grepl("Kat {x} y: <b>", p$data$.tooltip, fixed = TRUE)))
  testthat::expect_true(all(startsWith(p$data$.onclick, 'alert("Kat {x} y: ')))
})

testthat::test_that("translations change the headings of the tables", {
  tab <- makeme(
    ex_survey,
    dep = c_1:c_2,
    indep = x1_sex,
    type = "int_table_html",
    show_extremes = TRUE,
    digits = 1,
    table_main_question_as_header = FALSE,
    translations = list(
      table_heading_variable = "Sp\u00f8rsm\u00e5l",
      table_heading_n_valid = "N gyldige",
      table_heading_mean = "Gjennomsnitt",
      table_heading_max = "Maks"
    )
  )
  testthat::expect_equal(
    names(tab),
    c("Sp\u00f8rsm\u00e5l", "Gender", "N", "N gyldige", "N_missing", "Gjennomsnitt", "SD", "Median", "MAD", "IQR", "Min", "Maks")
  )
  # The translated statistics are rounded as before
  testthat::expect_equal(tab$Gjennomsnitt, round(tab$Gjennomsnitt, 1))
  testthat::expect_false(isTRUE(all.equal(tab$Gjennomsnitt, round(tab$Gjennomsnitt))))

  cat_tab <- makeme(
    ex_survey,
    dep = b_1:b_2,
    indep = x1_sex,
    type = "cat_table_html",
    table_main_question_as_header = FALSE,
    translations = list(table_heading_variable = "Sp\u00f8rsm\u00e5l")
  )
  testthat::expect_equal(names(cat_tab)[1], "Sp\u00f8rsm\u00e5l")

  # The main question as header, the default, still wins
  cat_tab <- makeme(
    ex_survey,
    dep = b_1:b_2,
    type = "cat_table_html",
    translations = list(table_heading_variable = "Sp\u00f8rsm\u00e5l")
  )
  testthat::expect_false("Sp\u00f8rsm\u00e5l" %in% names(cat_tab))
})

testthat::test_that("translations change the label and tooltip of int_plot_html", {
  pi <- makeme(
    ex_survey,
    dep = c_1:c_2,
    type = "int_plot_html",
    translations = list(
      int_plot_label = "Midt: %.*f",
      int_plot_tooltip = "S = %.*f, SD = %.*f\nMedian = %.*f, MAD = %.*f\nIQR = %.*f\nN = %d (gyldige), %d (mangler)\nMin = %.*f, Maks = %.*f"
    )
  )
  testthat::expect_true(all(startsWith(layer_labels(pi), "Midt: ")))
  tooltips <- unlist(lapply(pi$layers, function(l) {
    if (is.data.frame(l$data) && ".tooltip" %in% names(l$data)) l$data$.tooltip
  }))
  testthat::expect_true(length(tooltips) > 0)
  testthat::expect_true(all(grepl("(gyldige)", tooltips, fixed = TRUE)))
})

testthat::test_that("global_settings_set_language() sets every text, and \"en\" undoes it", {
  withr::defer({
    for (fn in c("makeme", "make_link", "txt_from_cat_mesos_plots")) {
      saros::global_settings_reset(fn_name = fn, quiet = TRUE)
    }
  })
  # Another setting, which the language must leave alone
  saros::global_settings_set(new = list(digits = 1), quiet = TRUE)

  testthat::expect_message(global_settings_set_language("nb"), "nb")

  makeme_settings <- saros::global_settings_get("makeme")
  testthat::expect_equal(makeme_settings$digits, 1)
  testthat::expect_equal(makeme_settings$data_label_decimal_symbol, ",")
  testthat::expect_equal(makeme_settings$translations$crowd_others, "Alle andre")
  # Keys the language does not set keep their default
  testthat::expect_equal(makeme_settings$translations$add_n_to_label_prefix, " (N = ")
  testthat::expect_equal(
    saros::global_settings_get("make_link")$link_prefix,
    "[last ned figurdata]("
  )
  txt <- saros::global_settings_get("txt_from_cat_mesos_plots")
  testthat::expect_equal(txt$selected_categories_last_split, " eller ")
  testthat::expect_true(all(grepl("m\u00e5lgruppen", c(txt$glue_str_pos, txt$glue_str_neg))))

  # No English text from saros in a figure or a table
  p <- makeme(ex_survey, dep = b_1:b_2, indep = x1_sex)
  for (heading in english_tooltip) {
    testthat::expect_false(any(grepl(heading, p$data$.tooltip, fixed = TRUE)))
  }
  testthat::expect_false(any(grepl("Dependent|Independent", p$data$.onclick)))
  tab <- makeme(
    ex_survey,
    dep = c_1:c_2,
    indep = x1_sex,
    type = "int_table_html",
    totals = TRUE,
    table_main_question_as_header = FALSE
  )
  testthat::expect_equal(names(tab)[1], "Sp\u00f8rsm\u00e5l")
  testthat::expect_false(any(c("N_valid", "N_missing", "Mean", "Mean_SE", "SD", "Max") %in% names(tab)))
  testthat::expect_true("Totalt" %in% as.character(tab$Gender))
  cat_tab <- makeme(ex_survey, dep = b_1:b_2, type = "cat_table_html", digits = 1)
  testthat::expect_true("Totalt (N)" %in% names(cat_tab))
  testthat::expect_true(any(grepl(",", unlist(cat_tab[, -1]), fixed = TRUE)))

  # Back to English: the factory defaults of the same settings
  testthat::expect_message(global_settings_set_language("en"), "en")
  defaults <- function(fn) .saros.env[[paste0(fn, "_defaults")]]
  testthat::expect_equal(
    saros::global_settings_get("makeme")$translations,
    defaults("makeme")$translations
  )
  testthat::expect_equal(saros::global_settings_get("makeme")$data_label_decimal_symbol, ".")
  testthat::expect_equal(saros::global_settings_get("makeme")$digits, 1)
  testthat::expect_equal(
    saros::global_settings_get("make_link")$link_prefix,
    defaults("make_link")$link_prefix
  )
  testthat::expect_equal(
    saros::global_settings_get("txt_from_cat_mesos_plots")$glue_str_pos,
    defaults("txt_from_cat_mesos_plots")$glue_str_pos
  )
})

testthat::test_that("global_settings_set_language() checks its language", {
  testthat::expect_error(global_settings_set_language("sv"), "language")
  testthat::expect_silent(global_settings_set_language("en", quiet = TRUE))
})
