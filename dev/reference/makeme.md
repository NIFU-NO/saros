# Embed Interactive Plot of Various Kinds Using Tidyselect Syntax

This function allows embedding of interactive or static plots based on
various types of data using tidyselect syntax for variable selection.

## Usage

``` r
makeme(
  data,
  dep = tidyselect::everything(),
  indep = NULL,
  type = c("auto", "cat_plot_html", "int_plot_html", "cat_table_html", "int_table_html",
    "sigtest_table_html", "cat_plot_docx", "int_plot_docx", "cat_table_docx",
    "chr_table_docx", "theme_table_html", "theme_plot_html"),
  ...,
  require_common_categories = TRUE,
  crowd = c("all"),
  mesos_var = NULL,
  mesos_group = NULL,
  mesos_parent_var = NULL,
  parent_includes_target = FALSE,
  simplify_output = TRUE,
  record_hidden = FALSE,
  hide_log = NULL,
  hide_log_columns = NULL,
  hide_for_crowd_if_all_na = TRUE,
  hide_for_crowd_if_valid_n_below = 0,
  hide_for_crowd_if_category_k_below = 2,
  hide_for_crowd_if_category_n_below = 0,
  hide_for_crowd_if_cell_n_below = 0,
  hide_for_crowd_if_indep_n_below = 0,
  hide_for_crowd_if_other_answers_n_below = 0,
  hide_for_crowd_if_valid_prop_below = 0,
  hide_prop_numerator = "valid",
  hide_prop_denominator = "asked",
  hide_for_crowd_if_units_below = 0,
  hide_for_crowd_if_unit_coverage_below = 0,
  hide_coverage_unit_var = NULL,
  hide_coverage_units = NULL,
  hide_coverage_unit_min_n = 1,
  hide_for_all_crowds_if_hidden_for_crowd = NULL,
  hide_against_subtraction = "no",
  hide_indep_cat_for_all_crowds_if_hidden_for_crowd = FALSE,
  add_n_to_dep_label = FALSE,
  add_n_to_indep_label = FALSE,
  add_n_to_label = FALSE,
  add_n_to_category = FALSE,
  totals = FALSE,
  categories_treated_as_na = NULL,
  label_separator = " - ",
  error_on_duplicates = TRUE,
  showNA = c("ifany", "always", "never"),
  data_label = c("percentage_bare", "percentage", "proportion", "count", "mean",
    "median"),
  data_label_position = c("center", "bottom", "top", "above"),
  html_interactive = TRUE,
  hide_axis_text_if_single_variable = TRUE,
  hide_label_if_prop_below = 0.01,
  inverse = FALSE,
  vertical = FALSE,
  digits = NULL,
  data_label_decimal_symbol = ".",
  x_axis_label_width = 25,
  strip_width = 25,
  sort_dep_by = ".variable_position",
  sort_indep_by = ".factor_order",
  sort_by = NULL,
  descend = NULL,
  descend_indep = FALSE,
  sort_dep_reference = NULL,
  sort_dep_difference = c("signed", "absolute"),
  dep_first_n = NULL,
  dep_last_n = NULL,
  themes = NULL,
  theme_score = c("mean", "share"),
  theme_positive = NULL,
  theme_min_answered = 0.5,
  side_columns = NULL,
  cycle_var = NULL,
  cycle_current = NULL,
  cycle_previous = NULL,
  cycle_comparable = NULL,
  cycle_display = c("bars", "panel"),
  labels_always_at_top = NULL,
  labels_always_at_bottom = NULL,
  table_wide = TRUE,
  table_main_question_as_header = TRUE,
  table_columns = NULL,
  show_extremes = FALSE,
  hide_median_if_n_below = 20,
  interval_label = c("median", "mean"),
  n_categories_limit = 12,
  translations = list(last_sep = " and ", table_heading_N = "Total (N)",
    table_heading_data_label = "%", add_n_to_dep_label_prefix = " (N = ",
    add_n_to_dep_label_suffix = ")", add_n_to_indep_label_prefix = " (N = ",
    add_n_to_indep_label_suffix = ")", add_n_to_label_prefix = " (N = ",
    add_n_to_label_suffix = ")", add_n_to_category_prefix = " (N = [",
    add_n_to_category_infix = ",", add_n_to_category_suffix = "])", by_total =
    "Everyone", sigtest_variable_header_1 = "Var 1", sigtest_variable_header_2 = "Var 2",
    crowd_all = "All", 
     crowd_target = "Target", crowd_others = "Others",
    crowd_parent = "Parent", hidden_note =
    "Not shown, as too few have answered or the answers vary too little.",
    hidden_note_some_prefix =
    "Not shown, as too few have answered or the answers vary too little: ",
    hidden_note_some_suffix = ".", hidden_note_subtraction =
    "Not shown, as the result of a small group could be worked out from it.",
    hidden_note_subtraction_some_prefix =
    "Not shown, as the result of a small group could be worked out from them: ", 
    
    tooltip_category = "Category", tooltip_dependent = "Dependent", tooltip_independent =
    "Independent group(s)", tooltip_percentage = "Percentage", tooltip_n_cell =
    "n (cell)", tooltip_n_indep_group = "N (per independent var; valid)", tooltip_n_dep =
    "N (total; valid)", onclick_dep_name = "Dependent variable name", onclick_indep_name
    = "Independent variable name", int_plot_label = "Median: %.*f", int_plot_label_mean
    = "Mean: %.*f", int_plot_tooltip =
    "M = %.*f, SD = %.*f\nMedian = %.*f, MAD = %.*f\nIQR = %.*f\nN = %d (valid), %d (miss)\nMin = %.*f, Max = %.*f",
    
     table_heading_variable = NA_character_, table_heading_n = "N",
    table_heading_n_valid = "N_valid", table_heading_n_missing = "N_missing",
    table_heading_mean = "Mean", table_heading_mean_se = "Mean_SE", table_heading_median
    = "Median", table_heading_sd = "SD", table_heading_mad = "MAD", table_heading_iqr =
    "IQR", table_heading_min = "Min", table_heading_max = "Max", table_heading_theme =
    "Theme", table_heading_share = "Share (%)", table_heading_key_figure = "Key figure",
    key_figures_none = "There are no key figures to show.", 
     index_note =
    "Average of %1$d questions, from %2$d (%3$s) to %4$d (%5$s).",
    index_note_numbers = "Average of %d questions.", side_heading_mean = "Mean",
    side_heading_share_na = "Don't know (%)", side_heading_mean_crowd = "Mean, %s",
    side_heading_change = "Change", side_heading_change_pp = "Change (pp)", totals_name =
    "Total"),
  plot_height = 15,
  colour_palette = NULL,
  colour_2nd_binary_cat = "#ffffff",
  colour_na = "grey",
  label_font_size = 9,
  main_font_size = 9,
  strip_font_size = 6,
  legend_font_size = 6,
  font_family = "sans",
  docx_template = NULL,
  docx_path = NULL
)
```

## Arguments

- data:

  *Your data.frame/tibble or survey design*

  `data.frame` or survey design // *required*

  The data to be used for plotting. A survey design, a `tbl_svy` from
  srvyr or a `survey.design` from survey, needs srvyr and works with the
  types `"cat_plot_html"`, `"cat_table_html"`, `"cat_plot_docx"` and
  `"cat_table_docx"`. Proportions, means, medians and
  `data_label = "count"` are then weighted. N, in tables, labels and
  tooltips, is the number of respondents, and so are the counts of the
  `hide_for_crowd_if_*` rules.

- dep, indep:

  *Variable selections*

  \<`tidyselect`\> // *Default:* `NULL`, meaning everything for dep,
  nothing for indep.

  Columns in `data`. `dep` is compulsory.

- type:

  *Kind of output*

  `scalar<character>` // *default:* `"auto"` (`optional`)

  The type of output to generate. Use `"auto"` (default) to
  automatically detect the appropriate type based on your dependent
  variables:

  - Numeric/integer variables → `"int_plot_html"`

  - Factor/character variables → `"cat_plot_html"`

  `"theme_table_html"` and `"theme_plot_html"` give one score for each
  theme of `themes`: see the section "Theme scores".

  `"int_plot_docx"` is the figure of `"int_plot_html"`, box plots of the
  numeric variables, for Word. Word's own charts, which
  `"cat_plot_docx"` makes, would store every answer in the document, so
  it is a picture.

  For a list of all registered types in your session, use
  [`get_makeme_types()`](https://nifu-no.github.io/saros/dev/reference/get_makeme_types.md).

- ...:

  *Dynamic dots*

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>

  Arguments forwarded to the corresponding functions that create the
  elements.

- require_common_categories:

  *Check common categories*

  `scalar<logical>` // *default:* `TRUE` (`optional`)

  Whether to check if all items share common categories.

- crowd:

  *Which group(s) to display results for*

  `vector<character>` // *default:* `"all"` (`optional`)

  Choose whether to produce results for target (mesos) group, others,
  parent, all, or combinations of these. `"others"` is the complement of
  `"target"`, so a variable hidden for the target by any of the
  `hide_for_crowd_if_*` rules is hidden for the others as well: a
  comparison group is of no use without the group it is compared with.
  This holds whether or not `"target"` is in `crowd`: for the others
  alone, the target is worked out but not shown. `"parent"` is the rest
  of the unit above the target, see `mesos_parent_var`, and follows the
  target in the same way. `hide_for_all_crowds_if_hidden_for_crowd`
  extends that to the remaining crowds.

- mesos_var:

  *Variable in `data` indicating groups to tailor reports for*

  `scalar<character>` // *default:* `NULL` (`optional`)

  Column name in data indicating the groups for which mesos reports will
  be produced.

- mesos_group:

  `scalar<character>` // *default:* `NULL` (`optional`)

  String, target group.

- mesos_parent_var:

  *Variable in `data` with the unit above each group*

  `scalar<character>` // *default:* `NULL` (`optional`)

  Column of `data` with the unit that each group of `mesos_var` belongs
  to, such as the institution of a study programme. Needed for
  `crowd = "parent"`. The parent of the target is looked up in the data,
  so the same chunk works for every group. It is an error if the
  target's rows have more than one parent, or none.

- parent_includes_target:

  *Whether the parent crowd includes the target*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  With `FALSE`, the default, the parent crowd is the other groups of the
  target's parent, like `"others"` within the parent. With `TRUE`, it is
  the parent as a whole, target included.

- simplify_output:

  `scalar<logical>` // *default:* `TRUE`

  If TRUE, a call that asks for a single crowd returns the output
  itself, not a list that holds it. A call that asks for several crowds
  always returns a named list with one element for each crowd that has
  something to show, also when the `hide_for_crowd_if_*` rules leave a
  single crowd. If no crowd has anything to show, the result is an empty
  data frame.

- record_hidden:

  *Record which questions are hidden*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  If `TRUE`, the result carries a record of the dependent variables that
  are not shown for each crowd, whether a `hide_for_crowd_if_*` rule hid
  them or the crowd had no answers to them.
  [`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md)
  turns the record into a note for the reader. The result is otherwise
  the same as without it. With `FALSE`, the default, the result has no
  record.

- hide_log:

  *Folder for a log of the hidden questions*

  `scalar<character>` // *default:* `NULL` (`optional`)

  A folder for a log of the questions that the `hide_for_crowd_if_*`
  rules hide when a document is rendered: one CSV file for each
  document, with a row for each question and crowd that is hidden, and
  the rule, threshold and value that hid it, and another with the
  settings of the rules in each call. Set it with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  to log a whole report, and read the log with
  [`read_hide_log()`](https://nifu-no.github.io/saros/dev/reference/read_hide_log.md).
  See the section *Hide log*. `NULL`, the default, writes no log.

- hide_log_columns:

  *Extra columns for the hide log*

  `named list` // *default:* `NULL` (`optional`)

  Columns to add to every row that `hide_log` writes, each a single
  value, e.g. `list(cycle = "2025", report_version = "1.2")`. The values
  are written as text.

- hide_for_crowd_if_all_na:

  *Deprecated*

  `scalar<boolean>` // *default:* `TRUE`

  No longer has any effect, and never reliably had one: a variable that
  is all `NA` for a crowd has nothing to show and is always hidden for
  that crowd. Supplying the argument, or setting it to `FALSE` through
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
  gives a deprecation warning. It will be removed in a future version.

- hide_for_crowd_if_valid_n_below:

  *Hide variable if variable has \< n observations*

  `scalar<integer>` or `vector<integer>` named by variable // *default:*
  `0`

  Whether to hide a variable for a crowd if variable contains fewer than
  n observations (always ignoring NA). The default hides nothing; see
  the section *Choosing thresholds*.

  Like the other `hide_for_crowd_if_*` thresholds, it can differ between
  variables: give whole numbers named by variable, and at most one value
  without a name for the variables not named, e.g.
  `c(follow_up_1 = 20, follow_up_2 = 20, 5)`. Without a value without a
  name, the variables not named get the default. A name that is not a
  column of `data` is an error, so that a typing error does not switch
  the rule off; a column that is not among `dep` is ignored, so that the
  thresholds of a whole report can be set once with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md).

- hide_for_crowd_if_category_k_below:

  *Hide variable if \< k categories*

  `scalar<integer>` or `vector<integer>` named by variable // *default:*
  `2`

  Whether to hide a variable for a crowd if variable contains fewer than
  k used categories (always ignoring NA). Defaults to `2` because a
  unitary plot/table is rarely informative. Can differ between
  variables, as `hide_for_crowd_if_valid_n_below` can.

- hide_for_crowd_if_category_n_below:

  *Hide variable if having a category with \< n observations*

  `scalar<integer>` or `vector<integer>` named by variable // *default:*
  `0`

  Whether to hide a variable for a crowd if variable contains a category
  with less than n observations (ignoring NA) Cells with a 0 count is
  not considered as these are usually not a problem for anonymity. Does
  not apply to a numeric variable, which has no categories, except in
  `type = "chr_table_html"` and `"chr_table_docx"`, which list its
  values. Can differ between variables, as
  `hide_for_crowd_if_valid_n_below` can.

- hide_for_crowd_if_cell_n_below:

  *Hide variable if having a cell with \< n*

  `scalar<integer>` or `vector<integer>` named by variable // *default:*
  `0`

  Whether to hide a variable for a crowd if the combination of dep-indep
  results in a cell with less than n observations (ignoring NA in
  `dep`). Cells with a 0 count is not considered as these are usually
  not a problem for anonymity. Respondents without a value of `indep`
  count as a category when the output shows them as one. Does not apply
  to a numeric `dep`, as for `hide_for_crowd_if_category_n_below`. Can
  differ between variables, as `hide_for_crowd_if_valid_n_below` can.

- hide_for_crowd_if_indep_n_below:

  *Hide variable if a category of `indep` has \< n observations*

  `scalar<integer>` or `vector<integer>` named by variable // *default:*
  `0`

  Whether to hide a variable for a crowd if fewer than n respondents in
  a category of `indep` have answered it.
  `hide_for_crowd_if_valid_n_below` counts the crowd as a whole, so
  without this rule an `indep` category with one respondent is shown.
  The whole variable is hidden, not only the category, since the
  category could often be worked out from the total. Categories without
  any answers are not considered. Respondents without a value of `indep`
  count as a category when the output shows them as one. Applies to
  numeric variables too, and does nothing without a categorical `indep`.
  Can differ between variables, as `hide_for_crowd_if_valid_n_below`
  can.

- hide_for_crowd_if_other_answers_n_below:

  *Hide variable if (nearly) everyone gave the same answer*

  `scalar<integer>` or `vector<integer>` named by variable // *default:*
  `0`

  Whether to hide a variable for a crowd if fewer than n respondents
  gave another answer than the most common one, in the crowd as a whole
  or in a category of `indep`. With `1`, a variable is hidden when
  everyone in one of these groups gave the same answer, and with `2`
  also when all but one did. It is a number, not a share, so that a
  large group in which 95 % agree is shown. Applies to numeric variables
  too, where equal numbers are the same answer. Categories of `indep`
  are considered as for `hide_for_crowd_if_indep_n_below`. Can differ
  between variables, as `hide_for_crowd_if_valid_n_below` can.

- hide_for_crowd_if_valid_prop_below:

  *Hide variable if too few of those who could have answered did*

  `scalar<double>` or `vector<double>` named by variable // *default:*
  `0`

  A share between 0 and 1. A variable is hidden for a crowd when the
  answers to it (see `hide_prop_numerator`) divided by the number who
  could have answered (see `hide_prop_denominator`) is below it. The
  share is compared as it is, without rounding: with `0.5`, 3 answers of
  6 are shown. Can differ between variables, as
  `hide_for_crowd_if_valid_n_below` can, e.g. to show a follow-up
  question only when at least half of the group has answered it.

- hide_prop_numerator:

  *What `hide_for_crowd_if_valid_prop_below` counts*

  `scalar<character>` // *default:* `"valid"` (`optional`)

  `"valid"`, the answers that are not `NA` and not in
  `categories_treated_as_na`, or `"all"`, every answer that is not `NA`.

- hide_prop_denominator:

  *Who could have answered, for `hide_for_crowd_if_valid_prop_below`*

  `scalar<character>` or `data.frame` // *default:* `"asked"`
  (`optional`)

  - `"asked"`: the respondents of the crowd who answered at least one of
    the dependent variables of the call, with any answer that is not
    `NA`.

  - `"respondents"`: all the respondents of the crowd, the rows of
    `data`.

  - A data frame with the size of each group, which need not be in the
    data, such as the number of registered students: a column named like
    `mesos_var` with the groups, and a numeric column `size`. The target
    has the size of `mesos_group`, the others the sum of the other
    groups, and `"all"` the sum of all. Without `mesos_var`, every crowd
    has the sum of `size`. It is an error if a group of `mesos_var` in
    the data has no size.

  Only used when `hide_for_crowd_if_valid_prop_below` is above 0.

- hide_for_crowd_if_units_below:

  *Hide variable if answers come from \< n units*

  `scalar<integer>` or `vector<integer>` named by variable // *default:*
  `0`

  A variable is hidden for a crowd when fewer than this many units have
  answered it, such as the study programmes of an institution. A unit
  counts when it has at least `hide_coverage_unit_min_n` valid answers.
  The units are in the column `hide_coverage_unit_var`. Can differ
  between variables, as `hide_for_crowd_if_valid_n_below` can, which
  limits the rule to the variables named.

- hide_for_crowd_if_unit_coverage_below:

  *Hide variable if answers come from too few of the units*

  `scalar<double>` or `vector<double>` named by variable // *default:*
  `0`

  A share between 0 and 1. A variable is hidden for a crowd when the
  units that have answered it, as for `hide_for_crowd_if_units_below`,
  divided by the units of the crowd, are below it, compared without
  rounding. The units of the crowd come from `hide_coverage_units`,
  which counts the units without any answers too. Can differ between
  variables.

- hide_coverage_unit_var:

  *The column of the units*

  `scalar<character>` // *default:* `NULL` (`optional`)

  The column of `data` with the units, for
  `hide_for_crowd_if_units_below` and
  `hide_for_crowd_if_unit_coverage_below`. Needed when one of them is
  above 0. When it is `mesos_var`, the report is for the units
  themselves, and the two rules are off.

- hide_coverage_units:

  *The number of units in each group*

  `data.frame` // *default:* `NULL` (`optional`)

  A data frame with a column named like `mesos_var` with the groups and
  a numeric column `units` with the number of units in each, including
  units without any respondents, which are not in `data`. The target has
  the units of `mesos_group`, the others the sum of the other groups,
  and `"all"` the sum of all; without `mesos_var`, every crowd has the
  sum. It is an error if a group of `mesos_var` in the data has no
  number. With `NULL`, the units of a crowd are those among its
  respondents.

- hide_coverage_unit_min_n:

  *When a unit counts as answering*

  `scalar<integer>` // *default:* `1` (`optional`)

  The number of valid answers to a variable a unit needs to count for
  `hide_for_crowd_if_units_below` and
  `hide_for_crowd_if_unit_coverage_below`.

- hide_for_all_crowds_if_hidden_for_crowd:

  *Conditional hiding*

  `scalar<character>` // *default:* `NULL` (`optional`)

  Select one of the `crowd` output groups. If selected, will hide a
  variable across all `crowd`-outputs if it for some reason is not
  displayed for that crowd. For instance, say:

  `crowd = c("target", "others", "all"), hide_for_crowd_if_valid_n_below = 10,`
  `hide_for_all_crowds_if_hidden_for_crowd = "target"`

  will hide variables from the others- and all-outputs if fewer than 10
  in the target-group answered them. The others-output follows the
  target-output in this respect even when this argument is `NULL`; see
  `crowd`.

- hide_against_subtraction:

  *Protect hidden groups from being worked out*

  `scalar<character>` // *default:* `"no"` (`optional`)

  When a question is hidden in the report of one group of `mesos_var`,
  its result can often be worked out from the reports of the others:
  everyone minus the groups that are shown. This hides more, where it is
  needed:

  - `"no"`: nothing more is hidden.

  - `"next_group"`: the question is hidden also for the smallest group
    that still shows it, and for more groups if needed. The other
    reports keep their comparison.

  - `"comparison"`: the question is hidden for the others, the parent
    and everyone, in the reports of all groups. Each group that is large
    enough keeps its own result.

  It is needed when the hidden groups, taken together, do not pass the
  `hide_for_crowd_if_*` rules, those for the share who answered and for
  units aside. With `mesos_parent_var`, the hidden groups of each parent
  must pass them too.

  Each call works this out from the groups in `data`, so all the reports
  must be made from the same data, with the same thresholds, and `data`
  must hold all the groups. Set it once for the whole project, with
  `mesos_var` and `mesos_group`, also for the calls that show only
  everyone. Does nothing without `mesos_var`.

- hide_indep_cat_for_all_crowds_if_hidden_for_crowd:

  *Conditionally hide independent categories*

  `scalar<logical>` // *default:* `FALSE`

  If `hide_for_all_crowds_if_hidden_for_crowd` is specified, should
  categories of the `indep` variable(s) be hidden for a crowd if it does
  not exist for the crowds specified in
  `hide_for_all_crowds_if_hidden_for_crowd`? This is useful when e.g.
  `indep` is academic disciplines, `mesos_var` is institutions, and a
  specific institution is not interested in seeing academic disciplines
  they do not offer themselves.

- add_n_to_dep_label, add_n_to_indep_label:

  *Add N= to the variable label*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  For some plots and tables it is useful to attach the `"N="` to the end
  of the label of the dependent and/or independent variable. Whether it
  is `N` or `N_valid` depends on your `showNA`-setting. See also
  `translations$add_n_to_dep_label_prefix`,
  `translations$add_n_to_dep_label_suffix`,
  `translations$add_n_to_indep_label_prefix`,
  `translations$add_n_to_indep_label_suffix`.

- add_n_to_label:

  *Add N= to the variable label of both dep and indep*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  For some plots and tables it is useful to attach the `"N="` to the end
  of the label. Whether it is `N` or `N_valid` depends on your
  `showNA`-setting. See also `translations$add_n_to_label_prefix` and
  `translations$add_n_to_label_suffix`.

- add_n_to_category:

  *Add N= to the category*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  For some plots and tables it is useful to attach the `"N="` to the end
  of the category. This will likely produce a range across the
  variables, hence an infix (comma) between the minimum and maximum can
  be specified. Whether it is `N` or `N_valid` depends on your
  `showNA`-setting. See also `translations$add_n_to_category_prefix`,
  `translations$add_n_to_category_infix`, and
  `translations$add_n_to_category_suffix`.

- totals:

  *Include totals*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  Whether to include totals in the output.

- categories_treated_as_na:

  *NA categories*

  `vector<character>` // *default:* `NULL` (`optional`)

  Categories of a categorical dependent variable that should be treated
  as NA, such as "Don't know" or "Not relevant". They are left out of
  the mean and median, and the `hide_for_crowd_if_*` rules do not count
  them as valid answers, as categories used or in cells. In figures and
  tables they go where NA goes under `showNA`: shown under their own
  labels, in the colour of NA, and counted in N and the proportions,
  when NA would be shown; dropped with `showNA = "never"`. They also
  come last when sorting. A numeric dependent variable has no
  categories, so this does not apply to it.

- label_separator:

  *How to separate main question from sub-question*

  `scalar<character>` // *default:* `" - "` (`optional`)

  Separator for main question from sub-question.

- error_on_duplicates:

  *Error or warn on duplicate labels*

  `scalar<logical>` // *default:* `TRUE` (`optional`)

  Whether to abort (`TRUE`) or warn (`FALSE`) if the same label (suffix)
  is used across multiple variables.

- showNA:

  *Show NA categories*

  `vector<character>` // *default:* `c("ifany", "always", "never")`
  (`optional`)

  Choose whether to show NA categories in the results.

- data_label:

  *Data label*

  `scalar<character>` // *default:* `"percentage_bare"` (`optional`)

  One of "percentage_bare", "percentage", "proportion", "count", "mean",
  or "median".

- data_label_position:

  *Data label position*

  `scalar<character>` // *default:* `"center"` (`optional`)

  Position of data labels on bars. One of "center" (middle of bar),
  "bottom" (bottom but inside bar), "top" (top but inside bar), or
  "above" (above bar outside).

- html_interactive:

  *Toggle interactive plot*

  `scalar<logical>` // *default:* `TRUE` (`optional`)

  Whether the plot is to be interactive (ggiraph) or static (ggplot2).

- hide_axis_text_if_single_variable:

  *Hide y-axis text if just a single variable*

  `scalar<boolean>` // *default:* `TRUE` (`optional`)

  Whether to hide text on the y-axis label if just a single variable.

- hide_label_if_prop_below:

  *Hide label threshold*

  `scalar<numeric>` // *default:* `0.01` (`optional`)

  Hide the data label of a category whose proportion is below this
  value, a number from 0 to 1. `0` hides none.

- inverse:

  *Flag to swap x-axis and faceting*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  If TRUE, swaps x-axis and faceting.

- vertical:

  *Display plot vertically*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  If TRUE, display plot vertically.

- digits:

  *Decimal places*

  `scalar<integer>` // *default:* `NULL` (`optional`)

  Number of decimal places. `NULL` gives 2 for
  `data_label = "proportion"` and 0 for every other data label. A number
  is used as given; below 2 for proportions it gives a warning, since a
  proportion rounded to a whole number is 0 or 1.

- data_label_decimal_symbol:

  *Decimal symbol*

  `scalar<character>` // *default:* `"."` (`optional`)

  Decimal marker, some might prefer a comma ',' or something else
  entirely.

- x_axis_label_width, strip_width:

  *Label width of x-axis and strip texts in plots*

  `scalar<integer>` // *default:* `25` (`optional`)

  Width of the labels used for the categorical column names in x-axis
  texts and strip texts.

- sort_dep_by:

  *What to sort dependent variables by*

  `vector<character>` // *default:* `".variable_position"` (`optional`)

  Sort dependent variables in output. When using `indep`-argument,
  sorting differs between ordered factors and unordered factors:
  Ordering of ordered factors is always respected in output (their
  levels define the base order). Unordered factors will be reordered by
  `sort_dep_by`.

  NULL or ".variable_position"

  :   Sort by variable position in the supplied data frame (default).

  ".variable_label"

  :   Sort by the variable labels.

  ".variable_name"

  :   Sort by the variable names.

  ".top"

  :   The proportion for the highest category available in the variable.

  ".upper"

  :   The sum of the proportions for the categories above the middle
      category.

  ".mid_upper"

  :   The sum of the proportions for the categories including and above
      the middle category.

  ".mid_lower"

  :   The sum of the proportions for the categories including and below
      the middle category.

  ".lower"

  :   The sum of the proportions for the categories below the middle
      category.

  ".bottom"

  :   The proportions for the lowest category available in the variable.

  ".range"

  :   The spread (max - min) of the category proportions within each
      variable: a measure of consensus, not of direction. A variable
      where one category dominates has a large range; a variable whose
      answers are spread evenly across all categories has a range near
      zero. With the default `descend`, `TRUE` for this sort, the most
      concentrated variables come first; use `descend = FALSE` to
      surface the most evenly split ones. It says nothing about which
      category dominates – use `.top` or `.bottom` for that.

  ".count"

  :   Sort by the cell count column.

  ".proportion"

  :   Sort by the proportion column.

  ".mean"

  :   Sort by the mean of the ordinal category codes.

  ".median"

  :   Sort by the median of the ordinal category codes.

  ".sum_value"

  :   Sort by the summed value column.

  character()

  :   Character vector of category labels. Note that the two forms use
      different bases. A **single** label orders by that category's
      `.count`. **Several** labels order by the summed `.sum_value`,
      which sums the proportions – or the counts when
      `data_label = "count"`. Across variables with unequal numbers of
      respondents the count and proportion orderings differ, so a single
      label and a one-element-longer vector can order the same data
      differently.

  Supplying a key outside this set raises an error listing the valid
  alternatives. See
  [`vignette("sorting", package = "saros")`](https://nifu-no.github.io/saros/dev/articles/sorting.md).

  For a **numeric** dependent variable the summary has no response
  categories, so only `".factor_order"`, `".variable_label"`,
  `".count"`, `".count_per_indep_group"`, `".mean"` and `".median"` can
  be honored – `".mean"` and `".median"` then refer to the dependent
  variable's own values within each independent group, rather than to
  ordinal category codes. The category-based keys and a vector of
  category labels raise an error there rather than being silently
  ignored.

- sort_indep_by:

  *What to sort independent variable categories by*

  `vector<character>` // *default:* `".factor_order"` (`optional`)

  Sort independent variable categories in output. When
  `".factor_order"`, preserves the original factor level order for the
  independent variable. Passing `NULL` is accepted and treated as
  `".factor_order"`.

  NULL

  :   No sorting - preserves original factor level order (default).

  ".top"

  :   The proportion for the highest category available.

  ".upper"

  :   The sum of the proportions for the categories above the middle
      category.

  ".mid_upper"

  :   The sum of the proportions for the categories including and above
      the middle category.

  ".mid_lower"

  :   The sum of the proportions for the categories including and below
      the middle category.

  ".lower"

  :   The sum of the proportions for the categories below the middle
      category.

  ".bottom"

  :   The proportions for the lowest category available.

  ".factor_order"

  :   Preserve the independent variable's factor level order (default).
      Equivalent to passing `NULL`.

  ".variable_label"

  :   Sort alphabetically by the independent category labels. An `NA`
      category stays last.

  ".count"

  :   Sort by cell count.

  ".count_per_indep_group"

  :   Sort by the total number of valid responses in each independent
      group, so the largest groups come first. Useful for ordering
      organizations, regions or similar by size rather than by response
      pattern.

  ".mean"

  :   Sort by the mean of the ordinal category codes.

  ".median"

  :   Sort by the median of the ordinal category codes.

  ".sum_value"

  :   Sort by the summed value column.

  character()

  :   Character vector of category labels whose summed values form the
      sort key.

  Supplying a key outside this set raises an error listing the valid
  alternatives. See
  [`vignette("sorting", package = "saros")`](https://nifu-no.github.io/saros/dev/articles/sorting.md).

- sort_by:

  *What to sort output by (legacy)*

  `vector<character>` // *default:* `NULL` (`optional`)

  **DEPRECATED:** Use `sort_dep_by` and `sort_indep_by` instead for
  clearer control. When specified, this parameter will be used for both
  dependent and independent sorting. If `NULL` (default), dependent
  variables will be sorted by `.variable_position`.

  NULL

  :   Uses `.variable_position` for dependent variables, no sorting for
      independent.

  ".top"

  :   The proportion for the highest category available in the variable.

  ".upper"

  :   The sum of the proportions for the categories above the middle
      category.

  ".mid_upper"

  :   The sum of the proportions for the categories including and above
      the middle category.

  ".mid_lower"

  :   The sum of the proportions for the categories including and below
      the middle category.

  ".lower"

  :   The sum of the proportions for the categories below the middle
      category.

  ".bottom"

  :   The proportions for the lowest category available in the variable.

  ".variable_label"

  :   Sort by the variable labels.

  ".variable_name"

  :   Sort by the variable names.

  ".variable_position"

  :   Sort by the variable position in the supplied data frame.

  ".by_group"

  :   The groups of the by argument.

  character()

  :   Character vector of category labels to sum together.

- descend:

  *Sorting order*

  `scalar<logical>` // *default:* `NULL` (`optional`)

  With `TRUE`, the largest value of `sort_dep_by` comes first, and with
  `FALSE` the smallest. First means the top of a horizontal bar chart
  and the first row of a table, so that the two show the questions in
  the same order. Works with both ordered and unordered factors - for
  ordered factors, it reverses the display order while preserving the
  inherent level ordering. See `arrange_section_by` for sorting of
  report sections.

  `NULL`, the default, depends on `sort_dep_by`: `FALSE` when it sorts
  by `".variable_position"`, `".variable_label"` or `".variable_name"`,
  so that the questions come in the order of the data or from A to Z,
  and `TRUE` when it sorts by a value, such as `".top"` or `".mean"`, so
  that the largest comes first. Before saros 2.0.0 the default was
  `TRUE`, which put the last question first (#740).

- descend_indep:

  *Sorting order for independent variables*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  Reverse sorting of `sort_indep_by` in figures and tables. Works with
  both ordered and unordered factors - for ordered factors, it reverses
  the display order while preserving the inherent level ordering. See
  `arrange_section_by` for sorting of report sections.

- sort_dep_reference:

  *Sort by the difference from a crowd*

  `scalar<character>` // *default:* `NULL` (`optional`)

  One of `"all"`, `"target"`, `"others"` and `"parent"`. The questions
  are then sorted by how far the crowd that chooses them is from this
  one in what `sort_dep_by` measures: a share (`".top"`, `".upper"`,
  `".mid_upper"`, `".mid_lower"`, `".lower"`, `".bottom"`, or one or
  more categories), `".mean"` or `".median"`. The reference need not be
  in `crowd`. See the section "First and last questions".

- sort_dep_difference:

  *How to sort by the difference*

  `scalar<character>` // *default:* `"signed"` (`optional`)

  With `sort_dep_reference`: `"signed"` sorts by the difference itself,
  so that with `descend = TRUE` the questions where the crowd is
  furthest above the reference come first and those where it is furthest
  below come last. `"absolute"` sorts by its size, so that the questions
  where the crowd is furthest from the reference, in either direction,
  come first.

- dep_first_n, dep_last_n:

  *Keep the first or last questions*

  `scalar<integer>` // *default:* `NULL` (`optional`)

  Keep only the first or the last `n` questions in the sorted order: for
  example, with `sort_dep_by = ".upper"`, the five questions with the
  largest and the five with the smallest share in the upper categories.
  See the section "First and last questions".

- themes:

  *Themes and their questions*

  `data.frame` // *default:* `NULL` (`optional`)

  For `type = "theme_table_html"` and `"theme_plot_html"`: a data frame
  with a row for each question of a theme, in the columns `theme` and
  `variable` (the column name of the question in `data`). The themes are
  shown in the order they first appear. It can be read from a
  spreadsheet. See the section "Theme scores".

- theme_score:

  *What a theme score is*

  `scalar<character>` // *default:* `"mean"` (`optional`)

  `"mean"`, the mean of an index made of the questions, or `"share"`,
  the share of positive answers, the categories of `theme_positive`.

- theme_positive:

  *Positive categories*

  `vector<character>` or `data.frame` // *default:* `NULL` (`optional`)

  For `theme_score = "share"`: the categories that count as positive. A
  character vector for every theme, or a data frame with the columns
  `theme` and `category`, a row for each positive category of a theme.

- theme_min_answered:

  *Share of a theme's questions to answer*

  `scalar<double>` // *default:* `0.5` (`optional`)

  A respondent gets a score for a theme when they have given a valid
  answer to at least this share of the theme's questions.

- side_columns:

  *Columns beside the bars*

  `vector<character>` // *default:* `NULL` (`optional`)

  For `type = "cat_plot_html"`: columns of numbers to the right of the
  bars, one line for each bar, in the order given. `"mean"` is the mean
  of the question, `"share_na"` the share of the answers in
  `categories_treated_as_na`, in percent, and `"mean_all"`,
  `"mean_target"`, `"mean_others"` and `"mean_parent"` the mean of that
  crowd. With `cycle_var`, `"change"` is the change in the mean from the
  previous cycle, and `"change_pp"` the change in percentage points in
  the categories of `sort_dep_by`. See the sections "Side columns" and
  "Survey cycles".

- cycle_var:

  *Variable in `data` with the survey cycle*

  `scalar<character>` // *default:* `NULL` (`optional`)

  Column of `data` with the survey cycle of each row, such as the year,
  to compare the current cycle with the previous one. It takes the place
  of `indep`. See the section "Survey cycles".

- cycle_current, cycle_previous:

  *The current and the previous cycle*

  `scalar<character>` // *default:* `NULL` (`optional`)

  Values of `cycle_var`. Rows of other cycles are left out.

- cycle_comparable:

  *Questions comparable with the previous cycle*

  `vector<character>` // *default:* `NULL` (`optional`)

  The questions whose previous cycle is shown, when it passes the hide
  rules. Leave out a question whose wording or scale has changed. With
  `NULL`, every question of `dep` is comparable.

- cycle_display:

  *How the previous cycle is shown*

  `scalar<character>` // *default:* `"bars"` (`optional`)

  `"bars"`: a bar for each cycle, the current on top. `"panel"`: a panel
  for each cycle, as with `inverse = TRUE`.

- labels_always_at_top, labels_always_at_bottom:

  *Top/bottom variables*

  `vector<character>` // *default:* `NULL` (`optional`)

  Column names in `data` that should always be placed at the top or
  bottom of figures/tables.

- table_wide:

  *Pivot table wider*

  `scalar<logical>` // *default:* `TRUE` (`optional`)

  Whether to pivot table wider.

- table_main_question_as_header:

  *Table main question as header*

  `scalar<logical>` // *default:* `TRUE` (`optional`)

  Whether the column of the questions has the main question as its
  heading, such as "How much do you like living in" above "Beijing" and
  "Brussels". In `chr_table_html`, whether the headings are the labels
  of the variables and not their names. The main question is not used
  where the rows have several, or where another column has the same
  heading. The heading is then `table_heading_variable` of
  `translations`, as with `FALSE`.

- table_columns:

  *The columns of `int_table_html`*

  `vector<character>` // *default:* `NULL` (`optional`)

  The statistics to show, in this order, from `"n"`, `"n_valid"`,
  `"n_missing"`, `"categories_treated_as_na"`, `"mean"`, `"sd"`,
  `"median"`, `"mad"`, `"iqr"`, `"min"` and `"max"`, e.g.
  `c("mean", "sd", "n_valid", "categories_treated_as_na")`.
  `"categories_treated_as_na"` is a column for each category of
  `categories_treated_as_na` that an ordered factor has, with the number
  of answers in it and the category as its heading. `NULL`, the default,
  shows them all, in the order above, but `"min"` and `"max"` only with
  `show_extremes = TRUE`.

  `int_table_html` takes ordered factors as well as numbers. The
  statistics are of the level codes, 1 for the first level and so on,
  without the categories of `categories_treated_as_na`, which are
  counted instead. `n_missing` is then the answers that are `NA`.

- show_extremes:

  *Show the minimum, maximum and outliers*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

  A minimum, a maximum or an outlier is usually the answer of one
  respondent. With `FALSE`, the default, `int_table_html` has no columns
  for the minimum and maximum, unless `table_columns` names them, and
  the box plots of `int_plot_html` and `int_plot_docx` have no points
  for outliers and no minimum and maximum in the tooltips. The violin
  behind each box still spans all the answers, so its ends are at the
  smallest and the largest of them, and the lines out of the box also
  end at an answer.

- hide_median_if_n_below:

  *The median only for groups with enough answers*

  `scalar<integer>` // *default:* `20` (`optional`)

  In the interval outputs, the median, MAD and IQR of a group with fewer
  valid answers than this are not shown: they are close to the answers
  of single respondents. They are `NA` in `int_table_html`. The box
  plots have a label with the mean for such a group, without a box and a
  violin. `0` shows them for every group.

- interval_label:

  *The statistic on the box plots*

  `scalar<character>` // *default:* `"median"` (`optional`)

  Whether the label on each box plot of `int_plot_html` and
  `int_plot_docx` is the `"median"` or the `"mean"`. The label is placed
  at its value. The mean suits an index of few questions, see
  [`add_index()`](https://nifu-no.github.io/saros/dev/reference/add_index.md),
  whose median has few possible values and can be the same for groups
  that differ. A group whose median `hide_median_if_n_below` hides
  always has the mean. The tooltips have both.

- n_categories_limit:

  *Limit for table wide format*

  `scalar<integer>` // *default:* `12` (`optional`)

  If there are more than this number of categories in the categorical
  variable, cat_table\_\* will have a long format instead of wide
  format. The same limit applies to the categories of the independent
  variable in `sigtest_table_*`, which otherwise gains a set of columns
  per category of `indep`.

- translations:

  *Localize your output*

  `list<character>`

  A list of translations where the name is the code and the value is the
  translation. See the examples. The list only needs the entries you
  want to change: an entry you leave out keeps its value from
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
  or else its default. `hidden_note`, `hidden_note_some_prefix`,
  `hidden_note_some_suffix`, `hidden_note_subtraction` and
  `hidden_note_subtraction_some_prefix` are the texts of
  [`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md).

  The entries starting with `tooltip_` are the headings of the tooltip
  of `cat_plot_html`, and `onclick_dep_name` and `onclick_indep_name`
  two more headings of the text shown on click. `int_plot_label`,
  `int_plot_label_mean` and `int_plot_tooltip` are the label, the label
  of a group whose median is hidden, and the tooltip of `int_plot_html`,
  as templates for [`sprintf()`](https://rdrr.io/r/base/sprintf.html):
  keep the placeholders, in their order. Statistics that `show_extremes`
  and `hide_median_if_n_below` hide are left out of the tooltip, with
  the text around them up to the nearest comma or line break. The
  entries starting with `table_heading_` are the column headings of the
  tables: `table_heading_N` and `table_heading_data_label` those of
  `cat_table_*`, the others those of `int_table_html`, and
  `table_heading_variable` the heading of the column of the questions in
  both where it is not the main question
  (`table_main_question_as_header`); with its default, `NA`, that column
  then keeps its internal name, such as `.variable_label`.
  `theme_table_html` is headed by `table_heading_theme`,
  `table_heading_mean` or `table_heading_share`, and `table_heading_n`.
  `table_heading_key_figure` and `key_figures_none` are the heading and
  a text of
  [`key_figures()`](https://nifu-no.github.io/saros/dev/reference/key_figures.md).
  `index_note` and `index_note_numbers` are the texts of
  [`index_note()`](https://nifu-no.github.io/saros/dev/reference/add_index.md),
  as templates for [`sprintf()`](https://rdrr.io/r/base/sprintf.html).
  `side_heading_mean`, `side_heading_share_na`,
  `side_heading_mean_crowd`, `side_heading_change` and
  `side_heading_change_pp` head the columns of `side_columns`;
  `side_heading_mean_crowd` is a template for
  [`sprintf()`](https://rdrr.io/r/base/sprintf.html), where `%s` is the
  name of the crowd. `by_total` names the total group of `totals = TRUE`
  in `cat_*` output, `totals_name` in `int_table_html`.
  [`global_settings_set_language()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set_language.md)
  sets all of them, and the texts of other functions, to one language.

- plot_height:

  *Height of a Word chart, in centimetres*

  `scalar<numeric>` // *default:* `15` (`optional`)

  The height in centimetres of the chart or figure that
  `"cat_plot_docx"` and `"int_plot_docx"` write to `docx_path`. `NULL`
  makes it the height of the text area of a page of `docx_template`. Its
  width is always that of the text area. A chart that is returned
  without `docx_path` has no size:
  [`crowd_plots_as_docx()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_docx.md)
  sets it. Until saros 2.0.0 the height was taken in inches.

- colour_palette:

  *Colour palette*

  `vector<character>` // *default:* `NULL` (`optional`)

  Must contain at least the number of unique values (including missing)
  in the data set.

- colour_2nd_binary_cat:

  *Colour for second binary category*

  `scalar<character>` // *default:* `"#ffffff"` (`optional`)

  Colour for the second category in binary variables. Often useful to
  hide this.

- colour_na:

  *Colour for NA category*

  `scalar<character>` // *default:* `"grey"` (`optional`)

  Colour as a single string for NA values, if showNA is "ifany" or
  "always".

- main_font_size, label_font_size:

  *Font sizes of general text and data labels*

  `scalar<integer>` // *default:* `9` (`optional`)

  ONLY FOR DOCX-OUTPUT. Other output is adjusted using e.g.
  ggplot2::theme() or set with a global theme (ggplot2::set_theme()).
  Font sizes for general text and for the data labels.

- strip_font_size, legend_font_size:

  *Font sizes of strip and legend text*

  `scalar<integer>` // *default:* `6` (`optional`)

  ONLY FOR DOCX-OUTPUT, as `main_font_size`. Font sizes for strip text
  and legend text.

- font_family:

  *Font family*

  `scalar<character>` // *default:* `"sans"` (`optional`)

  Word font family. See officer::fp_text.

- docx_template:

  *Filename or rdocx object*

  `scalar<character>|<rdocx>-object` // *default:* `NULL` (`optional`)

  Can be either a valid character path to a reference Word file, or an
  existing rdocx-object in memory.

- docx_path:

  *Word document to write*

  `scalar<character>` // *default:* `NULL` (`optional`)

  For the Word types: with `NULL`, the chart or table is returned, an
  mschart object for `"cat_plot_docx"`, a ggplot2 figure for
  `"int_plot_docx"` and a data frame for the tables, to be put in a
  document with
  [`crowd_plots_as_docx()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_docx.md)
  or officer. With a path, it is also written to a Word document there,
  made from `docx_template`, and returned invisibly. With several
  crowds, each gets a document of its own, named after the crowd, such
  as `report_target.docx` for `docx_path = "report.docx"`. The other
  types do not use it.

  Until saros 2.0.0 this was done by `path` and `docx_return_object`,
  which now stop with an error.

## Value

ggplot-object, optionally an extended ggplot object with ggiraph
features.

## Side columns

`side_columns` puts columns of numbers to the right of the bars of
`cat_plot_html`, with their headings above them, so that the mean of the
group, its share of "Don't know" and the means of other crowds can be
read on the same line as the bars. The columns are part of the figure,
so they are in the interactive figure and in a static one saved from it,
and their values are columns of the figure's data, `.side_mean`,
`.side_share_na`, `.side_mean_all` and so on, which
`make_link(data = fig$data)` saves.

- A mean is of the valid answers, as level codes, without
  `categories_treated_as_na`, as in `data_label = "mean"`, with 1
  decimal. A share is in percent, without decimals. Both use
  `data_label_decimal_symbol`. Survey data are weighted.

- `"share_na"` is the share of those who answered (not `NA`) who chose a
  category of `categories_treated_as_na`, which must be set.

- A comparison crowd follows the hide rules: a question hidden for it
  leaves its cell empty. The crowd need not be in `crowd`;
  `"mean_target"`, `"mean_others"` and `"mean_parent"` need `mesos_var`
  and `mesos_group`, and `"mean_parent"` also `mesos_parent_var`.

- With `indep`, there is a value for each group of the independent
  variable, from the same group of the comparison crowd.

- The bars must be horizontal (`vertical = FALSE`).

## Survey cycles

With both cycles in `data`, `cycle_var`, `cycle_current` and
`cycle_previous` compare the current cycle with the previous one, for
the questions that can be compared.

- The cycle is the independent variable: a bar for each cycle, the
  current on top, or with `cycle_display = "panel"` a panel for each. In
  a table, the current cycle comes first. `indep` cannot be used with
  it.

- The hide rules are applied to each cycle on its own. A question hidden
  in the current cycle is not shown. Its previous cycle is shown only
  when the question is in `cycle_comparable` and passes the hide rules
  in the previous cycle too, for the crowd and for the crowds it
  follows, such as the target for the others. The rule is applied to
  each crowd of `crowd`.

- `side_columns = "change"` shows the change in the mean, and
  `"change_pp"` the change in percentage points in the categories of
  `sort_dep_by`, such as `".upper"`, on the bar of the current cycle.
  The cell is empty when the previous cycle is not shown.

- `dep_first_n`, `dep_last_n` and `sort_dep_reference` rank the
  questions by the current cycle.

- It works for `cat_plot_html`, `cat_table_html`, `cat_plot_docx` and
  `cat_table_docx`, and with survey data.

## Theme scores

`type = "theme_table_html"` gives a table with a row for each theme of
`themes`: the theme, its score and the number of respondents scored.
`type = "theme_plot_html"` draws the scores as bars, the first theme at
the top. With several crowds there is one output for each, as for the
other types.

- Each respondent is scored first: the mean of their valid answers to
  the theme's questions, as level codes 1, 2, 3 and so on for a factor,
  or the share of them that are positive. The score of the theme is the
  mean of these over the respondents, weighted for survey data.

- A respondent is scored when they have given a valid answer to at least
  `theme_min_answered` of the theme's questions, by default half.

- `NA` and the categories of `categories_treated_as_na`, such as "Don't
  know", are not valid answers. The level codes are counted without
  them.

- The hide rules hide questions as usual, and a theme is scored from the
  questions left. A theme is hidden for a crowd when none of its
  questions are left, or when fewer respondents are scored than
  `hide_for_crowd_if_valid_n_below` (its value for the questions it does
  not name). A theme hidden for the target is hidden for the others and
  the parent, and one hidden for a crowd of
  `hide_for_all_crowds_if_hidden_for_crowd` for every crowd. With
  `hide_for_all_crowds_if_hidden_for_crowd = "target"` every crowd is
  scored from the same questions.

- The mean is of level codes, so the questions of a theme should have
  the same scale. `dep` can narrow the questions; by default every
  question in `themes` is used. `indep` is not supported.

- The score is rounded to `digits`, by default 1 decimal for a mean and
  none for a share, which is shown in percent.

## First and last questions

`dep_first_n` and `dep_last_n` keep the first or last *n* questions in
the order of `sort_dep_by` and `descend`, or of the difference from
`sort_dep_reference`. With `sort_dep_by = ".upper"` and the default
`descend`, which is `TRUE` for a sort by value, `dep_first_n = 5` keeps
the five questions with the largest share in the upper categories and
`dep_last_n = 5` the five with the smallest. The first come first in a
table and at the top of a figure.

- The first crowd in `crowd` chooses the questions; with
  `sort_dep_reference`, the first crowd in `crowd` that is not the
  reference. Every crowd then shows the same questions, in the same
  order.

- A question hidden for any of the crowds, or for the reference, is not
  among those to choose from.

- Questions with the same result keep their order in `dep`, so that
  exactly *n* are kept.

- The first and the last questions never overlap, also when they are
  made by two calls: with fewer than 2*n* questions to choose from, the
  first take the first half, rounded up, and the last the rest.

- The questions are sorted also when they are ordered factors, which
  `sort_dep_by` on its own leaves in their order.

- They work for the output types `"cat_plot_html"`, `"cat_table_html"`,
  `"cat_plot_docx"` and `"cat_table_docx"`.

- `record_hidden` reports only on the questions kept.

`sort_dep_reference` without `dep_first_n` and `dep_last_n` keeps every
question and sorts them by the difference.

## Choosing thresholds

With the defaults, only a question to which everyone in the crowd gave
the same answer is hidden, and no group is too small to show. What is
safe to publish depends on the survey and its readers, so the thresholds
are for the owner of the data to choose. For a public report on groups,
these are suggested, set once for the document:

    global_settings_set(
      new = list(
        hide_for_crowd_if_valid_n_below = 10,
        hide_for_crowd_if_indep_n_below = 10,
        hide_for_crowd_if_cell_n_below = 3,
        hide_for_crowd_if_other_answers_n_below = 2
      ),
      fn_name = "makeme"
    )

Statistical offices, archives and school authorities share these rules:

|  |  |
|----|----|
| Output | Common rule |
| Frequencies for a group | at least 10 respondents; not all in one category; no cells of 1 or 2 |
| Cross table by a background variable | at least 10 respondents in each background group; cells of at least 3; no group with all, or 90 % or more, in one category |
| Mean | at least 10 respondents behind each value |
| Median | at least 20 respondents |
| Minimum, maximum, outliers | not shown |
| Groups that overlap | hide a second group, or the total, too |
| Sensitive questions, such as bullying | at least 30 respondents; a suggestion that rests on one source |

The numbers are conventions. Three is the lowest with a statistical
basis (Ritchie 2022, <http://www.tdp.cat/issues21/abs.a445a21.php>), and
10 is the rule of thumb of the European guidelines for output checking
(Bond, Brandt and de Wolf 2015,
<https://cros.ec.europa.eu/system/files/2024-02/Output-checking-guidelines.pdf>).

- A number of respondents does not protect a group in which everyone
  gave the same answer. `hide_for_crowd_if_other_answers_n_below` covers
  that, for the crowd and for each category of `indep`; so does
  `hide_for_crowd_if_category_k_below`, for the crowd only.

- Both rules on `indep` hide the whole question for one category. Merge
  small categories first, or leave out `indep` for small groups.

- `hide_for_crowd_if_category_n_below` hides a whole question for one
  rare answer, in a group of any size. Use 3 for small groups and
  sensitive questions.

- For sensitive questions, name them in the thresholds, e.g.
  `hide_for_crowd_if_valid_n_below = c(bullying_1 = 30, bullying_2 = 30, 10)`.
  The 30 is from the Norwegian pupil survey, which hides small counts in
  groups under 30 for bullying (Utdanningsdirektoratet 2025). The
  article shows how to list the questions once.

- `hide_for_crowd_if_valid_prop_below` and the rules for units guard
  against answers that do not represent the group. They do not protect
  the respondents: the more of a group that answered, the easier it is
  to know who is behind a result.

For the median, and for the minimum, maximum and outliers, the defaults
of `hide_median_if_n_below` and `show_extremes` follow the table. In the
box plots, though, the coloured shape still ends at the smallest and the
largest answer. When there is a report for each group, set
`hide_against_subtraction` too: without it, a reader can subtract the
results of the other reports from those of everyone. The article
[*Reporting on one
group*](https://nifu-no.github.io/saros/dev/articles/crowds.html) has
the sources.

## Hide log

With `hide_log` set, every call made while a document is rendered writes
the questions it hides to `<hide_log>/<document>.csv`, where
`<document>` is the path of the document in the Quarto project without
its extension. Calls at the console write nothing. The columns are

- `document`, `chunk`: the document, as a path in the project, and the
  label of the code chunk.

- `variable`, `label`: the question.

- `mesos_var`, `mesos_group`, `crowd`: who it is hidden for. `crowd` is
  `"all"`, `"target"`, `"others"` or `"parent"`.

- `rule`: why. The name of the argument whose rule hid it, such as
  `"hide_for_crowd_if_valid_n_below"`; `"no_valid_answers"` when the
  crowd has no valid answers to it; `"others_follow_target"` or
  `"parent_follows_target"` when the others or the parent leave out what
  the target leaves out; `"hide_against_subtraction"`; or
  `"hide_for_all_crowds_if_hidden_for_crowd"`. A question that fails
  several rules gets the first of them, in the order of the arguments.

- `threshold`, `value`: the threshold of the rule for the question and
  the value observed, such as the number of valid answers. Both are
  empty for the last four rules.

- the columns of `hide_log_columns`.

The settings of the rules go to
`<hide_log>/<document>.hide-settings.csv`, also when nothing is hidden,
so that the log shows which thresholds a report was made with: those in
the call, those set with
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
and the defaults. It has a row for each call, or one for several calls
in a chunk with the same settings, with `document`, `chunk`, `type`,
`mesos_var`, `mesos_group` and `crowd`, a column for each
`hide_for_crowd_if_*` threshold, and the columns
`hide_for_all_crowds_if_hidden_for_crowd`, `categories_treated_as_na`,
`hide_prop_numerator`, `hide_prop_denominator`,
`hide_coverage_unit_var`, `hide_coverage_units` and
`hide_coverage_unit_min_n`, and those of `hide_log_columns`. A threshold
that differs between variables is written as in the call,
`b_1 = 100, 10`, and a data frame as `data frame`.
`read_hide_log(what = "settings")` reads it.

The first call of a render replaces the document's files, so a document
rendered again does not add its rows twice, and documents rendered at
the same time write to files of their own. A document that is not
rendered again, such as one Quarto takes from its freeze, keeps its
files.

A relative `hide_log` is taken from the folder of the Quarto project, so
that every document writes to the same folder. It is an error if the
folder is inside the output folder of the project (`_site` for a
website, `_book` for a book, or the `output-dir` of `_quarto.yml`): the
values in the log are what the rules keep from the readers.

The files are UTF-8 with a byte order mark, for spreadsheets. Their
separator is `;` when `data_label_decimal_symbol` is `","`, as
spreadsheets expect where the decimal mark is a comma, and `,`
otherwise.

## Examples

``` r
makeme(
  data = ex_survey,
  dep = b_1:b_2
)

makeme(
  data = ex_survey,
  dep = b_1:b_3, indep = c(x1_sex, x2_human),
  type = "sigtest_table_html"
)
#>   Var 1    Var 2                         .bi_test .p_value .variable_name_Males
#> 1   b_1   x1_sex Chi-squared Test of Independence    0.728                  b_1
#> 2   b_1 x2_human Chi-squared Test of Independence    0.536                 <NA>
#> 3   b_2   x1_sex Chi-squared Test of Independence    0.447                  b_2
#> 4   b_2 x2_human Chi-squared Test of Independence    0.955                 <NA>
#> 5   b_3   x1_sex Chi-squared Test of Independence    0.850                  b_3
#> 6   b_3 x2_human Chi-squared Test of Independence    0.260                 <NA>
#>   .variable_name_Females n_valid_Males n_valid_Females n_Males n_Females
#> 1                    b_1           151             149     151       149
#> 2                   <NA>            NA              NA      NA        NA
#> 3                    b_2           151             149     151       149
#> 4                   <NA>            NA              NA      NA        NA
#> 5                    b_3           151             149     151       149
#> 6                   <NA>            NA              NA      NA        NA
#>   .variable_position_Males .variable_position_Females
#> 1                       13                         13
#> 2                       NA                         NA
#> 3                       14                         14
#> 4                       NA                         NA
#> 5                       15                         15
#> 6                       NA                         NA
#>                       .variable_label_Males
#> 1  How much do you like living in - Beijing
#> 2                                      <NA>
#> 3 How much do you like living in - Brussels
#> 4                                      <NA>
#> 5 How much do you like living in - Budapest
#> 6                                      <NA>
#>                     .variable_label_Females
#> 1  How much do you like living in - Beijing
#> 2                                      <NA>
#> 3 How much do you like living in - Brussels
#> 4                                      <NA>
#> 5 How much do you like living in - Budapest
#> 6                                      <NA>
#>                .variable_label_prefix_Males
#> 1  How much do you like living in - Beijing
#> 2                                      <NA>
#> 3 How much do you like living in - Brussels
#> 4                                      <NA>
#> 5 How much do you like living in - Budapest
#> 6                                      <NA>
#>              .variable_label_prefix_Females .variable_name_Robot?
#> 1  How much do you like living in - Beijing                  <NA>
#> 2                                      <NA>                   b_1
#> 3 How much do you like living in - Brussels                  <NA>
#> 4                                      <NA>                   b_2
#> 5 How much do you like living in - Budapest                  <NA>
#> 6                                      <NA>                   b_3
#>   .variable_name_Definitely humanoid n_valid_Robot? n_valid_Definitely humanoid
#> 1                               <NA>             NA                          NA
#> 2                                b_1            156                         144
#> 3                               <NA>             NA                          NA
#> 4                                b_2            156                         144
#> 5                               <NA>             NA                          NA
#> 6                                b_3            156                         144
#>   n_Robot? n_Definitely humanoid .variable_position_Robot?
#> 1       NA                    NA                        NA
#> 2      156                   144                        13
#> 3       NA                    NA                        NA
#> 4      156                   144                        14
#> 5       NA                    NA                        NA
#> 6      156                   144                        15
#>   .variable_position_Definitely humanoid
#> 1                                     NA
#> 2                                     13
#> 3                                     NA
#> 4                                     14
#> 5                                     NA
#> 6                                     15
#>                      .variable_label_Robot?
#> 1                                      <NA>
#> 2  How much do you like living in - Beijing
#> 3                                      <NA>
#> 4 How much do you like living in - Brussels
#> 5                                      <NA>
#> 6 How much do you like living in - Budapest
#>         .variable_label_Definitely humanoid
#> 1                                      <NA>
#> 2  How much do you like living in - Beijing
#> 3                                      <NA>
#> 4 How much do you like living in - Brussels
#> 5                                      <NA>
#> 6 How much do you like living in - Budapest
#>               .variable_label_prefix_Robot?
#> 1                                      <NA>
#> 2  How much do you like living in - Beijing
#> 3                                      <NA>
#> 4 How much do you like living in - Brussels
#> 5                                      <NA>
#> 6 How much do you like living in - Budapest
#>   .variable_label_prefix_Definitely humanoid
#> 1                                       <NA>
#> 2   How much do you like living in - Beijing
#> 3                                       <NA>
#> 4  How much do you like living in - Brussels
#> 5                                       <NA>
#> 6  How much do you like living in - Budapest
makeme(
  data = ex_survey,
  dep = p_1:p_4, indep = x2_human,
  type = "cat_table_html"
)
#> # A tibble: 8 × 8
#>   To what extent do you agree or…¹ `Is respondent human?` Strongly disagree (%…²
#>   <ord>                            <fct>                  <chr>                 
#> 1 Red Party                        Robot?                 19                    
#> 2 Red Party                        Definitely humanoid    17                    
#> 3 Green Party                      Robot?                 25                    
#> 4 Green Party                      Definitely humanoid    14                    
#> 5 Yellow Party                     Robot?                 16                    
#> 6 Yellow Party                     Definitely humanoid    21                    
#> 7 Blue Party                       Robot?                 26                    
#> 8 Blue Party                       Definitely humanoid    19                    
#> # ℹ abbreviated names:
#> #   ¹​`To what extent do you agree or disagree to the following policies`,
#> #   ²​`Strongly disagree (%)`
#> # ℹ 5 more variables: `Somewhat disagree (%)` <chr>,
#> #   `Somewhat agree (%)` <chr>, `Strongly agree (%)` <chr>, `NA (%)` <chr>,
#> #   `Total (N)` <int>
makeme(
  data = ex_survey,
  dep = c_1:c_2, indep = x1_sex,
  type = "int_table_html"
)
#> # A tibble: 4 × 10
#>   How many years of ex…¹ Gender     N N_valid N_missing  Mean    SD Median   MAD
#>   <fct>                  <fct>  <int>   <int>     <int> <dbl> <dbl>  <dbl> <dbl>
#> 1 Company A              Males    151     151         0    21     5     20     5
#> 2 Company A              Femal…   149     149         0    20     5     21     5
#> 3 Company B              Males    151     151         0    20     5     20     5
#> 4 Company B              Femal…   149     149         0    20     5     20     4
#> # ℹ abbreviated name: ¹​`How many years of experience do you have in`
#> # ℹ 1 more variable: IQR <dbl>
makeme(
  data = ex_survey,
  dep = b_1:b_2,
  crowd = c("target", "others"),
  mesos_var = "f_uni",
  mesos_group = "Uni of A"
)
#> $Target

#> 
#> $Others

#> 
# Change one entry of `translations`; the others keep their defaults
makeme(
  data = ex_survey,
  dep = b_1:b_3,
  type = "cat_table_html",
  translations = list(table_heading_N = "N")
)
#> # A tibble: 3 × 5
#>   How much do you like living i…¹ `Not at all (%)` `A bit (%)` `A lot (%)`     N
#>   <ord>                           <chr>            <chr>       <chr>       <int>
#> 1 Beijing                         43               48          9             300
#> 2 Brussels                        48               42          10            300
#> 3 Budapest                        46               46          8             300
#> # ℹ abbreviated name: ¹​`How much do you like living in`

# \donttest{
# Columns beside the bars: the mean of Uni of A and the mean of everyone.
# Their values are columns of the figure's data.
p <- makeme(
  data = ex_survey,
  dep = p_1:p_4,
  crowd = "target",
  mesos_var = "f_uni",
  mesos_group = "Uni of A",
  side_columns = c("mean", "mean_all")
)
unique(p$data[c(".variable_label", ".side_mean", ".side_mean_all")])
#>    .variable_label .side_mean .side_mean_all
#> 1        Red Party   2.575758       2.776667
#> 5      Green Party   2.606061       2.773333
#> 9     Yellow Party   2.878788       2.843333
#> 13      Blue Party   2.548387       2.593985

# The current survey cycle next to the previous one. ex_survey has no
# cycles, so every other respondent is put in 2023 here.
cycles <- ex_survey
cycles$year <- rep(c(2025, 2023), length.out = nrow(cycles))
makeme(
  data = cycles,
  dep = p_1:p_4,
  type = "cat_table_html",
  cycle_var = "year",
  cycle_current = 2025,
  cycle_previous = 2023,
  cycle_comparable = c("p_1", "p_2", "p_3") # p_4 was worded differently
)
#> # A tibble: 7 × 8
#>   To what extent do you ag…¹ year  Strongly disagree (%…² Somewhat disagree (%…³
#>   <ord>                      <fct> <chr>                  <chr>                 
#> 1 Red Party                  2025  19                     25                    
#> 2 Red Party                  2023  17                     25                    
#> 3 Green Party                2025  22                     24                    
#> 4 Green Party                2023  17                     22                    
#> 5 Yellow Party               2025  20                     18                    
#> 6 Yellow Party               2023  17                     23                    
#> 7 Blue Party                 2025  23                     13                    
#> # ℹ abbreviated names:
#> #   ¹​`To what extent do you agree or disagree to the following policies`,
#> #   ²​`Strongly disagree (%)`, ³​`Somewhat disagree (%)`
#> # ℹ 4 more variables: `Somewhat agree (%)` <chr>, `Strongly agree (%)` <chr>,
#> #   `NA (%)` <chr>, `Total (N)` <int>
# In a figure, with the change in the mean beside the bars
p <- makeme(
  data = cycles,
  dep = p_1:p_4,
  cycle_var = "year",
  cycle_current = 2025,
  cycle_previous = 2023,
  side_columns = "change"
)
change <- unique(p$data[c(".variable_label", ".side_change")])
change[!is.na(change$.side_change), ] # on the bar of the current cycle
#>    .variable_label .side_change
#> 1        Red Party -0.086666667
#> 9      Green Party -0.160000000
#> 17    Yellow Party  0.006666667
#> 25      Blue Party  0.035760765

# One score for each theme: the mean of the level codes, or the share
# of positive answers
themes <- data.frame(
  theme = c(rep("Habits", 4), rep("Policies", 4)),
  variable = c(paste0("e_", 1:4), paste0("p_", 1:4))
)
makeme(data = ex_survey, type = "theme_table_html", themes = themes)
#> # A tibble: 2 × 3
#>   Theme     Mean     N
#>   <chr>    <dbl> <int>
#> 1 Habits     3     300
#> 2 Policies   2.7   300
makeme(
  data = ex_survey,
  type = "theme_table_html",
  themes = themes,
  theme_score = "share",
  theme_positive = c("Often", "Very often", "Somewhat agree", "Strongly agree")
)
#> # A tibble: 2 × 3
#>   Theme    `Share (%)`     N
#>   <chr>          <dbl> <int>
#> 1 Habits            38   300
#> 2 Policies          58   300

# The three questions with the largest share of "Yes"
makeme(
  data = ex_survey,
  dep = a_1:a_9,
  type = "cat_table_html",
  sort_dep_by = ".upper",
  dep_first_n = 3
)
#> # A tibble: 3 × 5
#>   `Do you consent to the following?` `No (%)` `Yes (%)` `NA (%)` `Total (N)`
#>   <fct>                              <chr>    <chr>     <chr>          <int>
#> 1 Agreement #4                       42       49        8                300
#> 2 Agreement #6                       45       46        9                300
#> 3 Agreement #2                       42       46        12               300
# The two questions where Uni of A differs most from everyone
makeme(
  data = ex_survey,
  dep = p_1:p_4,
  type = "cat_table_html",
  crowd = c("target", "all"),
  mesos_var = "f_uni",
  mesos_group = "Uni of A",
  sort_dep_by = ".upper",
  sort_dep_reference = "all",
  sort_dep_difference = "absolute",
  dep_first_n = 2
)
#> $Target
#> # A tibble: 2 × 6
#>   To what extent do you agree or…¹ Strongly disagree (%…² Somewhat disagree (%…³
#>   <fct>                            <chr>                  <chr>                 
#> 1 Green Party                      21                     33                    
#> 2 Red Party                        21                     32                    
#> # ℹ abbreviated names:
#> #   ¹​`To what extent do you agree or disagree to the following policies`,
#> #   ²​`Strongly disagree (%)`, ³​`Somewhat disagree (%)`
#> # ℹ 3 more variables: `Somewhat agree (%)` <chr>, `Strongly agree (%)` <chr>,
#> #   `Total (N)` <int>
#> 
#> $All
#> # A tibble: 2 × 6
#>   To what extent do you agree or…¹ Strongly disagree (%…² Somewhat disagree (%…³
#>   <fct>                            <chr>                  <chr>                 
#> 1 Green Party                      20                     23                    
#> 2 Red Party                        18                     25                    
#> # ℹ abbreviated names:
#> #   ¹​`To what extent do you agree or disagree to the following policies`,
#> #   ²​`Strongly disagree (%)`, ³​`Somewhat disagree (%)`
#> # ℹ 3 more variables: `Somewhat agree (%)` <chr>, `Strongly agree (%)` <chr>,
#> #   `Total (N)` <int>
#> 

# Hide a question whose answers come from too few units, here the study
# programmes of each university. Only law students were asked b_3.
programmes <- ex_survey
programmes$programme <- paste(
  programmes$f_uni,
  rep(c("Law", "Medicine", "Physics"), length.out = nrow(programmes))
)
programmes$b_3[!grepl("Law", programmes$programme)] <- NA
makeme(
  data = programmes,
  dep = b_1:b_3,
  type = "cat_table_html",
  crowd = "target",
  mesos_var = "f_uni",
  mesos_group = "Uni of A",
  hide_coverage_unit_var = "programme",
  hide_for_crowd_if_units_below = 2
)
#> # A tibble: 2 × 5
#>   How much do you like li…¹ `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>                     <chr>            <chr>       <chr>             <int>
#> 1 Beijing                   48               48          3                    66
#> 2 Brussels                  47               45          8                    66
#> # ℹ abbreviated name: ¹​`How much do you like living in`
# Or from too small a share of the units, counting the programmes
# without respondents: Uni of A has five
n_programmes <- data.frame(
  f_uni = paste("Uni of", c("A", "B", "C", "D", "E")),
  units = c(5, 3, 3, 4, 3)
)
makeme(
  data = programmes,
  dep = b_1:b_3,
  type = "cat_table_html",
  crowd = "target",
  mesos_var = "f_uni",
  mesos_group = "Uni of A",
  hide_coverage_unit_var = "programme",
  hide_coverage_units = n_programmes,
  hide_for_crowd_if_unit_coverage_below = 0.5
)
#> # A tibble: 2 × 5
#>   How much do you like li…¹ `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>                     <chr>            <chr>       <chr>             <int>
#> 1 Beijing                   48               48          3                    66
#> 2 Brussels                  47               45          8                    66
#> # ℹ abbreviated name: ¹​`How much do you like living in`

# A log of the questions that the hide rules hide, here b_1, which needs
# 100 answers (the others 10) and has 66 at Uni of A. The log is written
# only while a document is rendered, which knitr's option mimics here.
if (requireNamespace("knitr", quietly = TRUE)) {
  log_folder <- tempfile("hide_log")
  old <- options(knitr.in.progress = TRUE)
  tbl <- makeme(
    data = ex_survey,
    dep = b_1:b_3,
    type = "cat_table_html",
    crowd = "target",
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    hide_for_crowd_if_valid_n_below = c(b_1 = 100, 10),
    hide_log = log_folder
  )
  options(old)
  print(read_hide_log(log_folder))
  print(read_hide_log(log_folder, what = "settings"))
  unlink(log_folder, recursive = TRUE)
}
#>   document chunk variable                                    label mesos_var
#> 1 document  <NA>      b_1 How much do you like living in - Beijing     f_uni
#>   mesos_group  crowd                            rule threshold value
#> 1    Uni of A target hide_for_crowd_if_valid_n_below       100    66
#>   document chunk           type mesos_var mesos_group  crowd
#> 1 document  <NA> cat_table_html     f_uni    Uni of A target
#>   hide_for_crowd_if_valid_n_below hide_for_crowd_if_category_k_below
#> 1                   b_1 = 100, 10                                  2
#>   hide_for_crowd_if_category_n_below hide_for_crowd_if_cell_n_below
#> 1                                  0                              0
#>   hide_for_crowd_if_indep_n_below hide_for_crowd_if_other_answers_n_below
#> 1                               0                                       0
#>   hide_for_crowd_if_valid_prop_below hide_for_crowd_if_units_below
#> 1                                  0                             0
#>   hide_for_crowd_if_unit_coverage_below hide_against_subtraction
#> 1                                     0                       no
#>   hide_for_all_crowds_if_hidden_for_crowd categories_treated_as_na
#> 1                                    <NA>                     <NA>
#>   hide_prop_numerator hide_prop_denominator hide_coverage_unit_var
#> 1               valid                 asked                   <NA>
#>   hide_coverage_units hide_coverage_unit_min_n
#> 1                <NA>                        1

# A survey design as data: weighted proportions, and N the number of
# respondents
if (requireNamespace("srvyr", quietly = TRUE)) {
  weighted <- ex_survey
  weighted$weight <- rep(c(0.5, 1, 1.5), length.out = nrow(weighted))
  design <- srvyr::as_survey_design(weighted, ids = 1, weights = weight)
  makeme(
    data = design,
    dep = b_1:b_3,
    indep = x1_sex,
    type = "cat_table_html"
  )
}
#> # A tibble: 6 × 6
#>   How much do you like living …¹ Gender `Not at all (%)` `A bit (%)` `A lot (%)`
#>   <ord>                          <fct>  <chr>            <chr>       <chr>      
#> 1 Beijing                        Males  45               44          11         
#> 2 Beijing                        Femal… 42               50          8          
#> 3 Brussels                       Males  52               39          10         
#> 4 Brussels                       Femal… 46               46          8          
#> 5 Budapest                       Males  48               47          5          
#> 6 Budapest                       Femal… 44               48          8          
#> # ℹ abbreviated name: ¹​`How much do you like living in`
#> # ℹ 1 more variable: `Total (N)` <int>
# }
```
