#' Set Every Text for the Reader in One Language
#'
#' Sets, with [global_settings_set()], the texts that saros puts in front of
#' the reader, in every function that has them, so that a report in another
#' language has no English text from saros left (#666):
#'
#' - [makeme()]: `translations` (crowd names, table headings, the tooltip
#'   of `cat_plot_html` and the text shown on click, the label and tooltip
#'   of `int_plot_html`, the notes of [hidden_note()], the texts of [key_figures()] and
#'   [index_note()], the name of the total group) and `data_label_decimal_symbol`.
#' - [make_link()]: `link_prefix`.
#' - [txt_from_cat_mesos_plots()]: `glue_str_pos`, `glue_str_neg` and
#'   `selected_categories_last_split`.
#'
#' Only these settings change; other global settings are kept.
#' `language = "en"` sets them back to the defaults. A text can still be
#' changed afterwards, with [global_settings_set()] or in a call.
#'
#' @param language *Language*
#'
#'   `scalar<character>` // *default:* `"nb"`
#'
#'   `"nb"` for Norwegian bokmål, `"en"` for the English defaults.
#'
#' @param quiet *Quiet*
#'
#'   `scalar<logical>` // *default:* `FALSE`
#'
#'   Whether to say which settings were set.
#'
#' @return The settings that were set, invisibly: a list with one element
#'   for each function, named as in [global_settings_set()].
#' @export
#'
#' @examples
#' global_settings_set_language("nb")
#' makeme(data = ex_survey, dep = b_1:b_3, type = "cat_table_html")
#' global_settings_set_language("en")
global_settings_set_language <- function(
  language = c("nb", "en"),
  quiet = FALSE
) {
  language <- rlang::arg_match(language)
  settings <- language_settings(language)
  for (fn_name in names(settings)) {
    global_settings_set(
      new = settings[[fn_name]],
      fn_name = fn_name,
      quiet = TRUE
    )
  }
  if (isFALSE(quiet)) {
    cli::cli_inform(
      "The texts for the reader of {.fn {names(settings)}} are now set to {.val {language}}."
    )
  }
  invisible(settings)
}

# The settings of each language. "en" is the defaults of the same settings,
# so that it undoes any other language.
language_settings <- function(language) {
  nb <- language_settings_nb()
  if (identical(language, "nb")) {
    return(nb)
  }
  lapply(rlang::set_names(names(nb)), function(fn_name) {
    defaults <- .saros.env[[paste0(settings_store_name(fn_name), "_defaults")]]
    out <- defaults[names(nb[[fn_name]])]
    if (!is.null(out$translations)) {
      out$translations <- defaults$translations[names(nb[[fn_name]]$translations)]
    }
    out
  })
}

# Norwegian bokmål. The letters \u00e6, \u00f8 and \u00e5 are escaped, as R
# CMD check asks for ASCII in R code.
language_settings_nb <- function() {
  fail <- "Vises ikke, fordi for f\u00e5 har svart eller svarene varierer for lite"
  found <- "Vises ikke, fordi resultatet til en liten gruppe kunne regnes ut fra"
  list(
    makeme = list(
      data_label_decimal_symbol = ",",
      translations = list(
        last_sep = " og ",
        table_heading_N = "Totalt (N)",
        by_total = "Alle",
        crowd_all = "Alle",
        crowd_target = "Enheten",
        crowd_others = "Alle andre",
        crowd_parent = "Overordnet enhet",
        hidden_note = paste0(fail, "."),
        hidden_note_some_prefix = paste0(fail, ": "),
        hidden_note_some_suffix = ".",
        hidden_note_subtraction = paste0(found, " det."),
        hidden_note_subtraction_some_prefix = paste0(found, " dem: "),
        tooltip_category = "Kategori",
        tooltip_dependent = "Sp\u00f8rsm\u00e5l",
        tooltip_independent = "Gruppe(r)",
        tooltip_percentage = "Prosent",
        tooltip_n_cell = "n (celle)",
        tooltip_n_indep_group = "N (per gruppe; gyldige)",
        tooltip_n_dep = "N (totalt; gyldige)",
        onclick_dep_name = "Variabelnavn, sp\u00f8rsm\u00e5l",
        onclick_indep_name = "Variabelnavn, grupper",
        int_plot_label = "Median: %.*f",
        int_plot_label_mean = "Gjennomsnitt: %.*f",
        int_plot_tooltip = paste0(
          "Gjennomsnitt = %.*f, SD = %.*f\nMedian = %.*f, MAD = %.*f\n",
          "IQR = %.*f\nN = %d (gyldige), %d (mangler)\nMin = %.*f, Maks = %.*f"
        ),
        table_heading_variable = "Sp\u00f8rsm\u00e5l",
        table_heading_n = "N",
        table_heading_n_valid = "N gyldige",
        table_heading_n_missing = "N mangler",
        table_heading_mean = "Gjennomsnitt",
        table_heading_mean_se = "Standardfeil",
        table_heading_median = "Median",
        table_heading_sd = "Standardavvik",
        table_heading_mad = "MAD",
        table_heading_iqr = "IQR",
        table_heading_min = "Min",
        table_heading_max = "Maks",
        table_heading_theme = "Tema",
        table_heading_share = "Andel (%)",
        table_heading_key_figure = "N\u00f8kkeltall",
        key_figures_none = "Det finnes ingen n\u00f8kkeltall \u00e5 vise.",
        index_note = "Gjennomsnitt av %1$d sp\u00f8rsm\u00e5l, fra %2$d (%3$s) til %4$d (%5$s).",
        index_note_numbers = "Gjennomsnitt av %d sp\u00f8rsm\u00e5l.",
        side_heading_mean = "Snitt",
        side_heading_share_na = "Vet ikke (%)",
        side_heading_mean_crowd = "Snitt, %s",
        side_heading_change = "Endring",
        side_heading_change_pp = "Endring (%-poeng)",
        totals_name = "Totalt"
      )
    ),
    make_link = list(
      link_prefix = "[last ned figurdata]("
    ),
    txt_from_cat_mesos_plots = list(
      selected_categories_last_split = " eller ",
      glue_str_pos = c(
        paste0(
          "For {var} har m\u00e5lgruppen en h\u00f8yere andel respondenter ",
          "({group_1}) enn alle andre ({group_2}) som svarte {selected_categories}."
        ),
        paste0(
          "Flere respondenter svarte {selected_categories} p\u00e5 {var} i ",
          "m\u00e5lgruppen ({group_1}) enn i andre grupper ({group_2})."
        ),
        paste0(
          "For p\u00e5standen {var} var det flere som svarte {selected_categories} ",
          "i m\u00e5lgruppen ({group_1}) enn blant andre ({group_2})."
        )
      ),
      glue_str_neg = c(
        paste0(
          "For {var} har m\u00e5lgruppen en lavere andel respondenter ",
          "({group_1}) enn alle andre ({group_2}) som svarte {selected_categories}."
        ),
        paste0(
          "F\u00e6rre respondenter svarte {selected_categories} p\u00e5 {var} i ",
          "m\u00e5lgruppen ({group_1}) enn i andre grupper ({group_2})."
        ),
        paste0(
          "For p\u00e5standen {var} var det f\u00e6rre som svarte {selected_categories} ",
          "i m\u00e5lgruppen ({group_1}) enn blant andre ({group_2})."
        )
      )
    )
  )
}
