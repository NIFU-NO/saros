# Get Global Options for saros-functions

Get Global Options for saros-functions

## Usage

``` r
global_settings_get(fn_name = "makeme")
```

## Arguments

- fn_name:

  String, the name of the function whose settings to get, set or reset.
  One of `"makeme"`, `"make_link"`, `"n_range"`,
  `"fig_height_h_barchart"`, `"girafe"`, `"ggsaver"`,
  `"get_fig_title_suffix_from_ggplot"`, `"txt_from_cat_mesos_plots"`,
  `"insert_text"` and `"crowd_tables_as_tabset"`. `"n_range"` and
  `"n_rng"` are two names for the same settings, which
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  and
  [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  read. Any other name is an error.

## Value

List with options in R

## Examples

``` r
global_settings_get()
#> $type
#> [1] "auto"
#> 
#> $require_common_categories
#> [1] TRUE
#> 
#> $crowd
#> [1] "all"
#> 
#> $mesos_var
#> NULL
#> 
#> $mesos_group
#> NULL
#> 
#> $mesos_parent_var
#> NULL
#> 
#> $parent_includes_target
#> [1] FALSE
#> 
#> $simplify_output
#> [1] TRUE
#> 
#> $record_hidden
#> [1] FALSE
#> 
#> $hide_log
#> NULL
#> 
#> $hide_log_columns
#> NULL
#> 
#> $hide_for_crowd_if_all_na
#> [1] TRUE
#> 
#> $hide_for_crowd_if_valid_n_below
#> [1] 0
#> 
#> $hide_for_crowd_if_category_k_below
#> [1] 2
#> 
#> $hide_for_crowd_if_category_n_below
#> [1] 0
#> 
#> $hide_for_crowd_if_cell_n_below
#> [1] 0
#> 
#> $hide_for_crowd_if_indep_n_below
#> [1] 0
#> 
#> $hide_for_crowd_if_other_answers_n_below
#> [1] 0
#> 
#> $hide_for_crowd_if_valid_prop_below
#> [1] 0
#> 
#> $hide_prop_numerator
#> [1] "valid"
#> 
#> $hide_prop_denominator
#> [1] "asked"
#> 
#> $hide_for_crowd_if_units_below
#> [1] 0
#> 
#> $hide_for_crowd_if_unit_coverage_below
#> [1] 0
#> 
#> $hide_coverage_unit_var
#> NULL
#> 
#> $hide_coverage_units
#> NULL
#> 
#> $hide_coverage_unit_min_n
#> [1] 1
#> 
#> $hide_for_all_crowds_if_hidden_for_crowd
#> NULL
#> 
#> $hide_against_subtraction
#> [1] "no"
#> 
#> $hide_indep_cat_for_all_crowds_if_hidden_for_crowd
#> [1] FALSE
#> 
#> $add_n_to_dep_label
#> [1] FALSE
#> 
#> $add_n_to_indep_label
#> [1] FALSE
#> 
#> $add_n_to_label
#> [1] FALSE
#> 
#> $add_n_to_category
#> [1] FALSE
#> 
#> $totals
#> [1] FALSE
#> 
#> $categories_treated_as_na
#> NULL
#> 
#> $label_separator
#> [1] " - "
#> 
#> $error_on_duplicates
#> [1] TRUE
#> 
#> $showNA
#> [1] "ifany"
#> 
#> $data_label
#> [1] "percentage_bare"
#> 
#> $data_label_position
#> [1] "center" "bottom" "top"    "above" 
#> 
#> $html_interactive
#> [1] TRUE
#> 
#> $hide_axis_text_if_single_variable
#> [1] TRUE
#> 
#> $hide_label_if_prop_below
#> [1] 0.01
#> 
#> $inverse
#> [1] FALSE
#> 
#> $vertical
#> [1] FALSE
#> 
#> $digits
#> NULL
#> 
#> $data_label_decimal_symbol
#> [1] "."
#> 
#> $x_axis_label_width
#> [1] 25
#> 
#> $strip_width
#> [1] 25
#> 
#> $sort_dep_by
#> [1] ".variable_position"
#> 
#> $sort_indep_by
#> [1] ".factor_order"
#> 
#> $sort_by
#> NULL
#> 
#> $descend
#> NULL
#> 
#> $descend_indep
#> [1] FALSE
#> 
#> $sort_dep_reference
#> NULL
#> 
#> $sort_dep_difference
#> [1] "signed"   "absolute"
#> 
#> $dep_first_n
#> NULL
#> 
#> $dep_last_n
#> NULL
#> 
#> $themes
#> NULL
#> 
#> $theme_score
#> [1] "mean"  "share"
#> 
#> $theme_positive
#> NULL
#> 
#> $theme_min_answered
#> [1] 0.5
#> 
#> $side_columns
#> NULL
#> 
#> $cycle_var
#> NULL
#> 
#> $cycle_current
#> NULL
#> 
#> $cycle_previous
#> NULL
#> 
#> $cycle_comparable
#> NULL
#> 
#> $cycle_display
#> [1] "bars"  "panel"
#> 
#> $labels_always_at_top
#> NULL
#> 
#> $labels_always_at_bottom
#> NULL
#> 
#> $table_wide
#> [1] TRUE
#> 
#> $table_main_question_as_header
#> [1] FALSE
#> 
#> $table_columns
#> NULL
#> 
#> $show_extremes
#> [1] FALSE
#> 
#> $hide_median_if_n_below
#> [1] 20
#> 
#> $interval_label
#> [1] "median" "mean"  
#> 
#> $n_categories_limit
#> [1] 12
#> 
#> $translations
#> $translations$last_sep
#> [1] " and "
#> 
#> $translations$table_heading_N
#> [1] "Total (N)"
#> 
#> $translations$table_heading_data_label
#> [1] "%"
#> 
#> $translations$add_n_to_dep_label_prefix
#> [1] " (N = "
#> 
#> $translations$add_n_to_dep_label_suffix
#> [1] ")"
#> 
#> $translations$add_n_to_indep_label_prefix
#> [1] " (N = "
#> 
#> $translations$add_n_to_indep_label_suffix
#> [1] ")"
#> 
#> $translations$add_n_to_label_prefix
#> [1] " (N = "
#> 
#> $translations$add_n_to_label_suffix
#> [1] ")"
#> 
#> $translations$add_n_to_category_prefix
#> [1] " (N = ["
#> 
#> $translations$add_n_to_category_infix
#> [1] ","
#> 
#> $translations$add_n_to_category_suffix
#> [1] "])"
#> 
#> $translations$by_total
#> [1] "Everyone"
#> 
#> $translations$sigtest_variable_header_1
#> [1] "Var 1"
#> 
#> $translations$sigtest_variable_header_2
#> [1] "Var 2"
#> 
#> $translations$crowd_all
#> [1] "All"
#> 
#> $translations$crowd_target
#> [1] "Target"
#> 
#> $translations$crowd_others
#> [1] "Others"
#> 
#> $translations$crowd_parent
#> [1] "Parent"
#> 
#> $translations$hidden_note
#> [1] "Not shown, as too few have answered or the answers vary too little."
#> 
#> $translations$hidden_note_some_prefix
#> [1] "Not shown, as too few have answered or the answers vary too little: "
#> 
#> $translations$hidden_note_some_suffix
#> [1] "."
#> 
#> $translations$hidden_note_subtraction
#> [1] "Not shown, as the result of a small group could be worked out from it."
#> 
#> $translations$hidden_note_subtraction_some_prefix
#> [1] "Not shown, as the result of a small group could be worked out from them: "
#> 
#> $translations$tooltip_category
#> [1] "Category"
#> 
#> $translations$tooltip_dependent
#> [1] "Dependent"
#> 
#> $translations$tooltip_independent
#> [1] "Independent group(s)"
#> 
#> $translations$tooltip_percentage
#> [1] "Percentage"
#> 
#> $translations$tooltip_n_cell
#> [1] "n (cell)"
#> 
#> $translations$tooltip_n_indep_group
#> [1] "N (per independent var; valid)"
#> 
#> $translations$tooltip_n_dep
#> [1] "N (total; valid)"
#> 
#> $translations$onclick_dep_name
#> [1] "Dependent variable name"
#> 
#> $translations$onclick_indep_name
#> [1] "Independent variable name"
#> 
#> $translations$int_plot_label
#> [1] "Median: %.*f"
#> 
#> $translations$int_plot_label_mean
#> [1] "Mean: %.*f"
#> 
#> $translations$int_plot_tooltip
#> [1] "M = %.*f, SD = %.*f\nMedian = %.*f, MAD = %.*f\nIQR = %.*f\nN = %d (valid), %d (miss)\nMin = %.*f, Max = %.*f"
#> 
#> $translations$table_heading_variable
#> [1] NA
#> 
#> $translations$table_heading_n
#> [1] "N"
#> 
#> $translations$table_heading_n_valid
#> [1] "N_valid"
#> 
#> $translations$table_heading_n_missing
#> [1] "N_missing"
#> 
#> $translations$table_heading_mean
#> [1] "Mean"
#> 
#> $translations$table_heading_mean_se
#> [1] "Mean_SE"
#> 
#> $translations$table_heading_median
#> [1] "Median"
#> 
#> $translations$table_heading_sd
#> [1] "SD"
#> 
#> $translations$table_heading_mad
#> [1] "MAD"
#> 
#> $translations$table_heading_iqr
#> [1] "IQR"
#> 
#> $translations$table_heading_min
#> [1] "Min"
#> 
#> $translations$table_heading_max
#> [1] "Max"
#> 
#> $translations$table_heading_theme
#> [1] "Theme"
#> 
#> $translations$table_heading_share
#> [1] "Share (%)"
#> 
#> $translations$table_heading_key_figure
#> [1] "Key figure"
#> 
#> $translations$key_figures_none
#> [1] "There are no key figures to show."
#> 
#> $translations$index_note
#> [1] "Average of %1$d questions, from %2$d (%3$s) to %4$d (%5$s)."
#> 
#> $translations$index_note_numbers
#> [1] "Average of %d questions."
#> 
#> $translations$side_heading_mean
#> [1] "Mean"
#> 
#> $translations$side_heading_share_na
#> [1] "Don't know (%)"
#> 
#> $translations$side_heading_mean_crowd
#> [1] "Mean, %s"
#> 
#> $translations$side_heading_change
#> [1] "Change"
#> 
#> $translations$side_heading_change_pp
#> [1] "Change (pp)"
#> 
#> $translations$totals_name
#> [1] "Total"
#> 
#> 
#> $plot_height
#> [1] 15
#> 
#> $colour_palette
#> NULL
#> 
#> $colour_2nd_binary_cat
#> [1] "#ffffff"
#> 
#> $colour_na
#> [1] "grey"
#> 
#> $label_font_size
#> [1] 9
#> 
#> $main_font_size
#> [1] 9
#> 
#> $strip_font_size
#> [1] 6
#> 
#> $legend_font_size
#> [1] 6
#> 
#> $font_family
#> [1] "sans"
#> 
#> $docx_template
#> NULL
#> 
#> $docx_path
#> NULL
#> 
```
