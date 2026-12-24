# Changelog

## saros 2.0.0.9000

Development version of the 2.x line. It is not on CRAN. The 1.x line
continues on the `v1` branch, which receives bug fixes only.

### Breaking changes

Every change that makes a call, default or configuration written for 1.x
behave differently is listed here as it lands.

- The others now leave out what the target cannot show also when `crowd`
  asks for the others without the target
  ([\#649](https://github.com/NIFU-NO/saros/issues/649)). Since 1.6.3
  ([\#622](https://github.com/NIFU-NO/saros/issues/622)) a variable
  hidden for the target by a `hide_for_crowd_if_*` rule was hidden for
  the others too, but only in a call that also asked for the target.
  `crowd = "others"` still showed it, and `crowd = c("others", "all")`
  showed it for the others and for everyone, so that the target’s result
  could be had by subtraction. For the others, the target is now worked
  out whenever `mesos_var` and `mesos_group` are given, and not shown.
  **A call for the others without the target can show fewer variables
  than before, or nothing for a small group.** With
  `hide_for_all_crowds_if_hidden_for_crowd = "target"` such a call now
  hides them for `all` too, since the target is now worked out.
- The default of `digits` in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  is now `NULL`, which gives 2 decimal places for
  `data_label = "proportion"` and 0 for every other data label
  ([\#653](https://github.com/NIFU-NO/saros/issues/653)). With the old
  default, 0, every proportion was rounded to a whole number: a bar
  chart had the label 0 on every bar, and a table had empty cells. **A
  call with `data_label = "proportion"` and no `digits` now shows
  proportions such as 0.43**; every other call is unchanged. A `digits`
  given in the call or with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  is used as before, with a warning when it is below 2 for proportions.
- The mean and median of a categorical variable are now of the valid
  answers, whatever `showNA` says
  ([\#680](https://github.com/NIFU-NO/saros/issues/680)). With
  `showNA = "ifany"`, the default, or `"always"`, a missing answer was
  made the category `NA` at the end of the categories, and then counted
  in the mean and median as the highest category plus one: 3 Low, 4
  Some, 20 High and 13 missing gave a mean of 3.08 where the valid
  answers give 2.63. **This changes `data_label = "mean"` and
  `"median"`, and sorting by `.mean` and `.median`, for every variable
  with missing answers**, unless `showNA = "never"`. The missing answers
  are still shown, and counted in N, as before. The same holds for
  survey data.
- `categories_treated_as_na` now treats the listed categories as NA in
  the statistics and the hide rules, not only in sorting and colours
  ([\#655](https://github.com/NIFU-NO/saros/issues/655)). Answers such
  as “Don’t know” and “Not relevant” counted as valid answers: in the
  mean and median, as the highest categories, in the hide rules, so that
  a group with three valid answers and five “Don’t know” passed a
  threshold of five, and in N and the proportions whatever `showNA`
  said. They are now left out of the mean and median, and the
  `hide_for_crowd_if_*` rules do not count them as valid answers, as
  categories used or in cells. In figures and tables they go where NA
  goes: shown under their own labels, and counted in N and the
  proportions, when NA would be shown, and dropped with
  `showNA = "never"`, levels included. **This changes the means, N,
  proportions and hidden variables of every call that sets
  `categories_treated_as_na`.** In particular, under the default
  `hide_for_crowd_if_category_k_below = 2` a question answered only with
  one category and “Don’t know” is now hidden, since only one category
  is used. A variable whose answers are all such categories is hidden,
  as an all-NA one is. A numeric dependent variable has no categories
  and is unchanged.
- In `int_table_html`, `Min` and `Max` of a group without any values are
  now `NA` ([\#656](https://github.com/NIFU-NO/saros/issues/656)). They
  were `Inf` and `-Inf`, with a warning from
  [`min()`](https://rdrr.io/r/base/Extremes.html) and
  [`max()`](https://rdrr.io/r/base/Extremes.html).
- The download of an `int_plot_html` figure’s data now holds the
  statistics of the figure, not the answer of each respondent
  ([\#715](https://github.com/NIFU-NO/saros/issues/715)). The plot is
  drawn from the answers, and its `$data` holds one row per respondent
  and variable, with the exact value and the respondent’s group of
  `indep`. `make_link(data = p$data)`, which the report chunks drafted
  by saros.base write under every such figure, and
  `crowd_plots_as_tabset(save = TRUE)`, through
  `get_fig_title_suffix_from_ggplot(save = TRUE)`, wrote that table to a
  CSV that readers could download, so a report on a small group offered
  each member’s answers. They now write the table
  `makeme(type = "int_table_html")` gives for the same call: N, mean,
  SD, median, MAD, IQR, minimum and maximum for each variable and group.
  **What changes for code written for 1.x:** the CSV next to an
  `int_plot_html` figure has these columns and one row per variable and
  group, and its file name, a hash of the content, changes. The plot and
  the values in its `$data` are unchanged. Other data is written as
  before.
- [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  now makes an interactive figure also of a plot without fill levels,
  such as that of `makeme(type = "theme_plot_html")`
  ([\#706](https://github.com/NIFU-NO/saros/issues/706)). It returned
  such a plot unchanged, so the figure was a static image in an HTML
  report and the tooltips of its interactive layers were lost. **What
  changes for code written for 1.x:**
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  on a ggplot without a `fill` mapping returns a `girafe` widget where
  it returned the ggplot, unless `interactive = FALSE` or knitr renders
  a format other than HTML. Plots from `cat_plot_html` and
  `int_plot_html` have fill levels and are unchanged.
- The exported functions besides
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  now check their arguments, with the error of
  [\#641](https://github.com/NIFU-NO/saros/issues/641): the argument,
  what it must be, and what was supplied
  ([\#710](https://github.com/NIFU-NO/saros/issues/710)). Several took
  an invalid value as something else. `make_link(folder = 3)` wrote the
  file to the working directory, and a `file_prefix` that was not a
  string was dropped.
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  and
  [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  with a `glue_template_1` or `glue_template_2` that was not a string
  returned `"[300-NA]"` or `""`.
  [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  and
  [`get_dep_label_prefix()`](https://nifu-no.github.io/saros/dev/reference/get_dep_label_prefix.md)
  returned `""` for an object that is no output of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  such as a number, `NA` or a list of crowds, and
  [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  took a `save` that was not `TRUE` or `FALSE` as `FALSE`.
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  ignored a `new` that was a list without names, and
  `check_quarto_website_index(quiet = 1)` was taken as `TRUE`. Others
  failed with an error from deep inside: `girafe(1)` with
  `$ operator is invalid for atomic vectors`,
  `global_settings_set(new = 1)` with `is.list(val) is not TRUE`,
  `check_quarto_website_index(1)` with `invalid 'path' argument`,
  `n_range(1)` with `Can't select within an unnamed vector`, and
  `crowd_output(1)` with an error from
  [`crowd_plots_as_officer()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_officer.md).
  `ggsaver(1, "x.png")` and `make_link(p, file_suffix = 3)` asked “Do
  you have write access?” although the folder was writable: an error in
  writing a file now asks that only when the error comes from the file
  system, and otherwise shows the cause. Every output of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  is still accepted by these two: a plot, a table, a Word document,
  `NULL`, and the empty data frame that
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  returns when the hide rules leave nothing to show. They return `""`
  where there is nothing to say, as before, and
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  returns an empty data frame for an empty one. **What changes for code
  written for 1.x:** a call with such a value that returned something
  now fails; `folder = NULL` and `file_prefix = NULL`, the defaults of
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md),
  still mean the working directory and no prefix.
- With `showNA = "ifany"`, the default, `cat_table_html` and
  `cat_table_docx` now have an `NA (%)` column only when an answer is
  missing ([\#739](https://github.com/NIFU-NO/saros/issues/739)). The
  column was there in every table, empty when no answer was missing, as
  if `showNA` were `"always"`. **What changes for code written for
  1.x:** a table of variables without missing answers has one column
  fewer. Code that selects the `NA (%)` column by name, or the columns
  after it by position, must allow for that; `showNA = "always"` keeps
  the column.
- The data of a `cat_plot_html` figure with an `indep` now holds the
  groups in the column of the independent variable, not the keys that
  sort the bars within each panel, such as `"Males___Budapest"`
  ([\#742](https://github.com/NIFU-NO/saros/issues/742)).
  `make_link(data = p$data)`, which the report chunks drafted by
  saros.base write under every such figure, put the keys in the CSV for
  download, as did the survey cycles, with values such as
  `"2025___Budapest"`. The keys are now in a column of their own,
  `.x_sort_key`, which places the bars; the figure is unchanged. **What
  changes for code written for 1.x:** `p$data` and the CSV have the
  groups, such as `"Males"`, and one column more. Code that stripped the
  suffix from the keys still works, as there is none to strip.
- The questions now come in the order of the data by default, the first
  at the top of a figure and in the first row of a table
  ([\#740](https://github.com/NIFU-NO/saros/issues/740)). The default of
  `descend` in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  is now `NULL`, which depends on `sort_dep_by`: `FALSE` for
  `".variable_position"`, the default sort, and for `".variable_label"`
  and `".variable_name"`, so that these come in the order of the data or
  from A to Z, and `TRUE` for a sort by a value, such as `".top"` or
  `".mean"`, so that the largest still comes first. With the old
  default, `TRUE`, every figure and table sorted by position put the
  last question first. A figure and a table of the same questions list
  them in the same order, and `descend` reverses both. **What changes
  for code written for 1.x:** a call that leaves out `descend` and sorts
  by position, label or name shows its questions in the reverse of their
  1.x order, and `dep_first_n` with such a sort keeps the first
  questions of the data rather than the last. `descend = TRUE` gives the
  1.x order. Calls that sort by a value, and calls that set `descend`,
  are unchanged.
- `makeme(type = "sigtest_table_html")` now tests two numeric variables,
  and a numeric `indep` gives one row
  ([\#718](https://github.com/NIFU-NO/saros/issues/718)). A numeric
  `dep` by a numeric `indep`, as in
  `makeme(ex_survey, dep = c_1, indep = c_2, type = "sigtest_table_html")`,
  stopped. It now gets Spearman’s rank correlation, since survey scales
  are often skewed and have few distinct values. A categorical `dep` by
  a numeric `indep` gave a row for each value of the `indep`, all with
  the same p-value and with the descriptives grouped by that value. It
  now gives one row, with the columns of the `dep` as without `indep`.
  Both get the column `n_pairs`, the number of respondents who answered
  both, which the test uses. Other tests were fixed on the way. An
  ordered factor with a number or with another ordered factor got
  Spearman’s correlation, but its p-value was always `NA`. An integer
  variable got no test. An ordered factor without `indep` got no test,
  and now gets the goodness-of-fit test of a factor. A factor `dep` by
  an ordered `indep` ranked the codes of the unordered `dep`, and now
  ranks the ordered `indep`. Where the roles are swapped, so that the
  `indep` is tested across the categories of the `dep`, the test is
  named “ANOVA (indep by dep)” or “Kruskal-Wallis chisq (indep by dep)”.
  **What changes for code written for 1.x:** a categorical `dep` by a
  numeric `indep` gives one row instead of one for each value, without
  the column of the `indep`, and its `.bi_test` is “ANOVA (indep by
  dep)” instead of “ANOVA”. A factor `dep` by an ordered `indep` gets
  another p-value, and “Kruskal-Wallis chisq (indep by dep)”. Ordered
  and integer variables get a test and a p-value where `.bi_test` or
  `.p_value` was `NA`. Other calls give the same output.
- The `data` that
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  gives a
  [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  method for each crowd now holds only the columns that the arguments of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  name ([\#745](https://github.com/NIFU-NO/saros/issues/745)): `dep`,
  without the questions hidden for the crowd, `indep`, `mesos_var`,
  `mesos_parent_var`, `cycle_var` and `hide_coverage_unit_var`. It held
  every other column of the data too, copied for each crowd, and a call
  with crowds on wide data paid for each of them. With 50 000 rows and
  300 unused columns, `crowd = c("target", "others", "all")` took 1.00 s
  and now takes 0.72 s, against 0.64 s without the unused columns. The
  output of the built-in types is unchanged, `.variable_position`
  included, which is still the column of a question in the data given to
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
  **What changes for code written for 1.x:** a
  [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  method of your own, for a `type` of your own, gets `NULL` for a column
  of `data` that no argument names. The built-in types do not read such
  columns, and saros.base defines no methods.
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  has the argument `docx_path` in place of `path` and
  `docx_return_object`, which now stop with an error that says how to
  rewrite the call
  ([\#735](https://github.com/NIFU-NO/saros/issues/735)). `path` was
  ignored without a message unless `docx_return_object = FALSE` was also
  given, and `docx_return_object`, `TRUE` by default, returned the chart
  or table, while `FALSE` returned an officer document. With
  `docx_path = NULL`, the default, the Word types return the chart or
  table, as before. With a path, they also write it to a Word document
  there, made from `docx_template`, and return the chart or table
  invisibly. With several crowds, each crowd gets a document of its own,
  such as `report_target.docx` and `report_others.docx` for
  `docx_path = "report.docx"`, where `path` wrote every crowd to the
  same file and kept only the last. **What changes for code written for
  1.x:** a call with `path` or `docx_return_object`, or after a
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  that sets either, stops. Drop `docx_return_object = TRUE`, and write
  `docx_path = "x.docx"` for
  `path = "x.docx", docx_return_object = FALSE`. An officer document in
  memory, which `docx_return_object = FALSE` without `path` gave, is no
  longer returned: put the chart or table in a document with
  [`crowd_plots_as_docx()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_docx.md)
  or officer, e.g. `officer::body_add_chart()`. A call that writes a
  file returns the chart or table, not the path of the file.
- `plot_height` in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  is now in centimetres, and `NULL` makes a Word chart as tall as the
  text area of a page
  ([\#758](https://github.com/NIFU-NO/saros/issues/758)). It was passed
  on as inches, without a unit in
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  so the default, 15, made the chart or figure that `"cat_plot_docx"`
  and `"int_plot_docx"` write to `docx_path` 38.1 cm tall, more than an
  A4 or Letter page. With the same default it is now 15 cm. The width is
  still that of the text area of `docx_template`, and a chart returned
  without `docx_path` still has no size of its own. **What changes for
  code written for 1.x:** a chart that
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  writes to a Word document is 2.54 times less tall for the same
  `plot_height`. Multiply a height meant in inches by 2.54, or use
  `plot_height = NULL` for the height of the page. (1.x wrote the
  document with `path`, which since
  [\#735](https://github.com/NIFU-NO/saros/issues/735) stops with an
  error that points to `docx_path`.)
- [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  now returns its link visibly
  ([\#741](https://github.com/NIFU-NO/saros/issues/741)). It returned it
  invisibly, so a chunk that called
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  alone showed nothing, though the link is what the function is for.
  [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  already returned its text visibly. **What changes for code written for
  1.x:** a chunk that calls
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  without assigning the result now shows the link in the document, as
  `[1] "[download figure data](...)"`. The chapters drafted by
  saros.base assign it, as in `link <- saros::make_link(...)`, and use
  it in inline R, which is unchanged.
- A setting of `NULL` made with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  is now used, as
  [`?global_settings_set`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  says, instead of the default of the argument
  ([\#768](https://github.com/NIFU-NO/saros/issues/768)). The `NULL` was
  stored, but
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  and the other functions with settings took it as “not set”:
  `global_settings_set(list(plot_height = NULL))` gave charts of 15 cm,
  not the height of the page
  ([\#758](https://github.com/NIFU-NO/saros/issues/758)).
  `global_settings_set(..., null_deletes = TRUE)` removes a setting, so
  that the default is used. **What changes for code written for 1.x:**
  after
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  with a `NULL` for an argument, calls get `NULL` for it. Where `NULL`
  is allowed, as for `digits` or `plot_height`, that is the meaning that
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  gives `NULL`. Where it is not, as for `showNA`, the call stops with an
  error that names the argument and says that it may come from
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md);
  it used to run with the default. To go back to the default, remove the
  setting with `null_deletes = TRUE` or
  [`global_settings_reset()`](https://nifu-no.github.io/saros/dev/reference/global_settings_reset.md).
- [`crowd_plots_as_docx()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_docx.md)
  has the arguments `plot_width` and `plot_height`, in centimetres, in
  place of `chart_width` and `chart_height`, which were in inches
  ([\#769](https://github.com/NIFU-NO/saros/issues/769)). They now use
  the unit of `makeme(plot_height = )`
  ([\#758](https://github.com/NIFU-NO/saros/issues/758)). `NULL`, the
  default, is still the width or the height of the text area of a page
  of `docx_template`, and
  [`crowd_output()`](https://nifu-no.github.io/saros/dev/reference/crowd_output.md)
  passes them on as before. **What changes for code written for 1.x:** a
  call with `chart_width` or `chart_height`, by name or by position,
  stops with an error that names the new arguments. Write
  `plot_width = 15.24` for `chart_width = 6`: multiply a size in inches
  by 2.54.
- The thresholds `hide_for_crowd_if_category_n_below` and
  `hide_for_crowd_if_cell_n_below` no longer apply to numeric questions
  ([\#516](https://github.com/NIFU-NO/saros/issues/516)). Each distinct
  number counted as a category, so a threshold set for a whole report
  with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  hid nearly every numeric question: in `ex_survey`,
  `hide_for_crowd_if_category_n_below = 3` removed every table and box
  plot of `c_1`, which has 151 different values. The other rules apply
  to numeric questions as before, `hide_for_crowd_if_valid_n_below`
  included. `"chr_table_html"` and `"chr_table_docx"`, which list the
  values themselves, still follow both rules. **What changes for code
  written for 1.x:** a call with one of these thresholds, for a numeric
  `dep` in `"int_table_html"`, `"int_plot_html"`, `"int_plot_docx"`,
  `"sigtest_table_html"` or a theme score, now shows the questions that
  the threshold hid. To hide a numeric question in a small group, use
  `hide_for_crowd_if_valid_n_below`. It counts the whole crowd, not each
  category of `indep`.
- The interval outputs no longer show the minimum, maximum and outliers,
  nor the median of small groups, as these can be the answers of single
  respondents ([\#778](https://github.com/NIFU-NO/saros/issues/778)).
  `"int_table_html"` has no columns for the minimum and maximum, and the
  median, MAD and IQR are `NA` for groups with fewer than 20 valid
  answers. The box plots of `"int_plot_html"` and `"int_plot_docx"` have
  no points for outliers and no minimum and maximum in the tooltips, and
  a group with fewer than 20 valid answers is a label with its mean,
  without a box and a violin. The violins of the other groups still end
  at the smallest and the largest answer. Downloads of the figures’ data
  follow the table. The new arguments `show_extremes = FALSE` and
  `hide_median_if_n_below = 20` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  control this, and `int_plot_label_mean` in `translations` is the new
  label. **What changes for code written for 1.x:** the same call gives
  a table with two columns fewer and with `NA` for small groups, and
  plots without outliers and without boxes for small groups.
  `show_extremes = TRUE` and `hide_median_if_n_below = 0`, in the call
  or for a whole report with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
  give the output of 1.x. `table_columns` that names `"min"` and `"max"`
  still shows them.
- `hide_for_crowd_if_cell_n_below` counts the respondents without a
  value of `indep` where the output shows them
  ([\#785](https://github.com/NIFU-NO/saros/issues/785)). With
  `showNA = "ifany"`, the default, or `"always"`, they are a row or a
  bar of their own, and the rule let a single respondent there through.
  They are not counted with `showNA = "never"`. The two new rules
  `hide_for_crowd_if_indep_n_below` and
  `hide_for_crowd_if_other_answers_n_below` do the same. **What changes
  for code written for 1.x:** a call that sets this threshold can hide
  more questions. Set `showNA = "never"` to leave these respondents out
  of both the output and the rule.
- [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  now gives the right shares when the plots have an `indep`
  ([\#792](https://github.com/NIFU-NO/saros/issues/792)). The plot data
  then has a set of proportions for each category of `indep`, and the
  text added them up: with 0.47 of the men and 0.56 of the women in the
  target group, it said that 1.03 of the group had answered so. The
  differences between the crowds were inflated too, so there were
  sentences on questions where the crowds hardly differ. The text now
  gives the share among all the respondents in the plot, or in the total
  group with `totals = TRUE`, and the wording is unchanged. **Reports
  with such plots, among them those from chunk template variant 4 of
  saros.base, get other numbers and usually fewer sentences** when they
  are rendered again. Plots without an `indep` give the same text as
  before. Plot data made by hand with the proportions of several groups
  needs the column `.count`; without it there is a warning and no text.
- Tables now have the question as the heading of the column of the
  questions, such as “How much do you like living in” above “Beijing”
  and “Brussels” (NIFU-NO/saros.base#209). The default of
  `table_main_question_as_header` in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  is now `TRUE`. With `FALSE`, a report that did not set
  `table_heading_variable` of `translations` showed its readers the
  internal name `.variable_label`. This applies to `cat_table_html`,
  `cat_table_docx` and `int_table_html`. `chr_table_html` and
  `chr_table_docx` are headed by the labels of the variables, and not by
  their names. **What changes for code written for 1.x:** code that
  finds the column by its name, as in `table$.variable_label`, must use
  the question, or `table[[1]]`, and so must code that reads the CSV
  file from `make_link(data = table)`.
  `global_settings_set(list(table_main_question_as_header = FALSE), fn_name = "makeme")`
  gives the old headings, and a `table_heading_variable` of your own is
  used only with `FALSE`, as before. A table with several questions does
  not get them joined into one heading, and a question with the text of
  another heading, such as the label of `indep`, no longer stops
  `cat_table_html` with “Names must be unique”: the heading is then as
  with `FALSE`.
- `int_plot_html` and `int_plot_docx` no longer title an axis
  `.variable_label` or `.value`, the names of internal columns. Such an
  axis now has no title. Axes titled by the label of a variable are
  unchanged.

### New Features

- [`add_index()`](https://nifu-no.github.io/saros/dev/reference/add_index.md)
  adds an index to the data: the average of a set of questions for each
  respondent, by the rules of the theme scores, with `reverse` for
  questions worded in the opposite direction. The index is a numeric
  variable for
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
  [`index_note()`](https://nifu-no.github.io/saros/dev/reference/add_index.md)
  gives a sentence for the caption with the number of questions and what
  the ends of the scale mean, in Norwegian after
  `global_settings_set_language("nb")`.
- `makeme(interval_label = "mean")` puts the mean on the box plots of
  `int_plot_html` and `int_plot_docx` in place of the median. Of an
  index of few questions the median has few possible values, so groups
  that differ can have the same.
- [`key_figures()`](https://nifu-no.github.io/saros/dev/reference/key_figures.md)
  gives a table with the key figures of a mesos group, such as the
  number invited and the response rate, for the first page of its report
  ([\#796](https://github.com/NIFU-NO/saros/issues/796)). It takes one
  data frame with the figures of all groups and finds those of
  `mesos_group`, with the total beside them if `total = TRUE`. Without
  `mesos_group`, as in a national report, it gives the total. A group
  without figures gives a warning, and a sentence for the reader in
  place of the table. The new `translations` entries are
  `table_heading_key_figure` and `key_figures_none`, with Norwegian
  texts in `global_settings_set_language("nb")`.
- Figures fit the slides when a report is rendered to PowerPoint
  ([\#294](https://github.com/NIFU-NO/saros/issues/294)).
  [`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md),
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  and
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  give at most the height of a slide, which is `fig-height` in the YAML
  of the document, and
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  divides a chart that needs more over several figures, with the same
  legend and axis. A question stays whole, with all its groups, when it
  fits a slide. The chunks need no change. Render with the Quarto format
  `saros-pptx`, which saros.base 2.x adds to a project, to give each
  figure a slide of its own with a title. Other formats are unchanged.
- `makeme(hide_against_subtraction = )` keeps readers from working out a
  hidden result from the reports of other groups
  ([\#779](https://github.com/NIFU-NO/saros/issues/779)). When a
  question is hidden in the report of one group, everyone minus the
  groups that are shown gives its result. `"next_group"` also hides the
  question for the smallest group that still shows it, and for more
  groups if needed; `"comparison"` hides the others, the parent and
  everyone in all the reports instead. `"no"`, the default, hides
  nothing more. More is hidden only where the hidden groups, taken
  together, do not pass the `hide_for_crowd_if_*` rules, with
  `mesos_parent_var` also within each parent. Each call works it out
  from its data, so all the reports must have the same data and
  thresholds.
  [`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md)
  has a text of its own for these questions, `hidden_note_subtraction`
  and `hidden_note_subtraction_some_prefix` in `translations`, and the
  hide log records the rule and the setting. The article *Reporting on
  one group* has an example.
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  has two new hide rules that also look at each category of `indep`.
  Both are off by default. `hide_for_crowd_if_indep_n_below` hides a
  question when a category of `indep` has fewer respondents with an
  answer than this
  ([\#776](https://github.com/NIFU-NO/saros/issues/776)).
  `hide_for_crowd_if_valid_n_below` counts the crowd as a whole, so a
  category with one respondent was shown, with that person’s answer as
  mean, minimum and maximum. `hide_for_crowd_if_other_answers_n_below`
  hides a question when fewer respondents than this gave another answer
  than the most common one, in the crowd or in a category of `indep`
  ([\#777](https://github.com/NIFU-NO/saros/issues/777)): with 1 when
  everyone in a group gave the same answer, with 2 also when all but one
  did. Both hide the whole question, as one category could often be
  worked out from the total, and both apply to numeric questions.
  Respondents without a value of `indep` count as a category when the
  output shows them as one. As the other rules, they can differ between
  questions, count for the others when they hide a question for the
  target, and are in the hide log. The section *Choosing thresholds* of
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  suggests 10 and 2 for public reports.
- The hide log now also records the settings of the hide rules
  ([\#516](https://github.com/NIFU-NO/saros/issues/516)). With
  `hide_log` set, every rendered document writes
  `<document>.hide-settings.csv` next to its log, with the thresholds
  and the other settings of the rules in each
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  call, whether they come from the call, from
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  or from the defaults. It is written also when nothing is hidden, so
  that the log shows which thresholds a report was made with.
  `read_hide_log(folder, what = "settings")` reads it;
  `read_hide_log(folder)` reads the hidden questions, as before.
- [`quarto_docx_post_render()`](https://nifu-no.github.io/saros/dev/reference/quarto_docx_post_render.md)
  repairs the tables of Word files that Quarto renders
  ([\#362](https://github.com/NIFU-NO/saros/issues/362)). In Word,
  Quarto puts each table with a `tbl-` label inside a table with one
  cell. The columns then do not fit their contents, every column is
  centred, also those that are to be left-aligned, and Word reports the
  file as damaged when the table comes from gt, flextable or tinytable
  0.20.0, or when a callout with `appearance="simple"` ends with a
  table. Add `Rscript -e "saros::quarto_docx_post_render()"` to
  `post-render` in `_quarto.yml`, next to
  [`quarto_pdf_post_render()`](https://nifu-no.github.io/saros/dev/reference/quarto_pdf_post_render.md),
  or call the function with the paths of the files. It changes nothing
  else in the file, and leaves a file with nothing to repair as it is.
  Font, size and bold headings still come from the package that makes
  the table, or from the “Table” style of the `reference-doc`. The
  package now imports xml2, which officer already needs.
- `makeme(type = "int_plot_docx")` now makes the figure of
  `"int_plot_html"`, box plots of numeric variables, for Word
  ([\#717](https://github.com/NIFU-NO/saros/issues/717)). It was a
  choice of `type` without a method, and stopped with an error that read
  as if a package were missing. The figure goes into the document as a
  picture drawn by R. A box plot of Word’s own, as
  [`mschart::ms_boxplotchart()`](https://ardata-fr.github.io/mschart/reference/ms_boxplotchart.html)
  makes, would compute its boxes from the answers and store each of them
  in the document. With `docx_return_object = TRUE`, the default, the
  figure is returned as a ggplot2 object.
  [`crowd_plots_as_officer()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_officer.md)
  and
  [`crowd_plots_as_docx()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_docx.md)
  now take these next to the charts of `"cat_plot_docx"`, and insert
  them with
  [`officer::body_add_gg()`](https://davidgohel.github.io/officer/reference/body_add_gg.html);
  a ggplot2 figure in their list was skipped with a warning. The error
  for a type without a method now names the types there are, and how to
  add one of your own.
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  has two new output types that sum up each theme in one number, for the
  first page of a report: `type = "theme_table_html"`, a table with the
  theme, its score and the number of respondents scored, and
  `type = "theme_plot_html"`, a bar for each theme
  ([\#660](https://github.com/NIFU-NO/saros/issues/660)). `themes` gives
  the themes as a data frame with a row for each question, in the
  columns `theme` and `variable`, so it can come from a spreadsheet.
  `theme_score = "mean"` (the default) scores the mean of an index of
  the questions, as level codes; `theme_score = "share"` the share of
  positive answers, the categories of `theme_positive`, a vector for all
  themes or a data frame with the columns `theme` and `category`. Each
  respondent is scored first, over the theme’s questions they answered,
  and the theme’s score is the mean over the respondents, weighted for
  survey data. A respondent is scored after answering at least
  `theme_min_answered` of the theme’s questions, by default half. `NA`
  and `categories_treated_as_na`, such as “Don’t know”, are not counted
  as answers. There is one output for each crowd. The hide rules hide
  questions as usual, and a theme is scored from the questions left; it
  is hidden when none are left, or when fewer respondents than
  `hide_for_crowd_if_valid_n_below` are scored, and then also for the
  crowds that follow that crowd. The new `translations` entries
  `table_heading_theme` and `table_heading_share` head the table (“Tema”
  and “Andel (%)” with `global_settings_set_language("nb")`). See the
  section *Theme scores* of
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  can now show only the questions with the highest or the lowest
  results, and sort the questions by how far a group is from a reference
  crowd ([\#661](https://github.com/NIFU-NO/saros/issues/661)).
  `dep_first_n` and `dep_last_n` keep the first or last *n* questions in
  the order of `sort_dep_by` and `descend`: with
  `sort_dep_by = ".upper"`, `dep_first_n = 5` keeps the five questions
  with the largest share in the upper categories, and `dep_last_n = 5`
  the five with the smallest. `sort_dep_reference` names the crowd to
  compare with, such as `"all"` for the national result, and sorts by
  the difference in the share, `.mean` or `.median` that `sort_dep_by`
  names; `sort_dep_difference = "absolute"` sorts by its size, so that
  `dep_first_n` keeps the questions where the group is furthest from the
  reference in either direction. The first crowd in `crowd` chooses the
  questions, and every crowd shows the same questions in the same order.
  A question hidden for any of the crowds, or for the reference, is
  never chosen. Questions with equal results keep their order in `dep`,
  so exactly *n* are kept, and the first and the last never share a
  question: with fewer than 2*n* questions, the first take the first
  half, rounded up, and the last the rest. This works for figures and
  tables of categorical questions (`cat_plot_html`, `cat_table_html`,
  `cat_plot_docx`, `cat_table_docx`), and sorts ordered factors too,
  which `sort_dep_by` on its own leaves in their order. See the section
  *First and last questions* of
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  can now put columns of numbers to the right of the bars of
  `type = "cat_plot_html"`, on the same line as each bar, with
  `side_columns` ([\#657](https://github.com/NIFU-NO/saros/issues/657)).
  The keywords are `"mean"`, the mean of the question; `"share_na"`, the
  share in percent of those who answered who chose one of
  `categories_treated_as_na`, such as “Don’t know”; and `"mean_all"`,
  `"mean_target"`, `"mean_others"` and `"mean_parent"`, the mean of that
  crowd, which need not be in `crowd`. For example,
  `side_columns = c("mean", "share_na", "mean_all")` shows the mean of
  the group, its share of “Don’t know” and the national mean. A mean is
  of the level codes of the valid answers, with 1 decimal; survey data
  are weighted. A crowd compared with follows the hide rules, and a
  question hidden for it leaves its cell empty. With `indep`, each group
  is compared with the same group of the other crowd. The headings are
  on a second axis above the bars, from the new `translations` entries
  `side_heading_mean`, `side_heading_share_na` and
  `side_heading_mean_crowd` (“Snitt”, “Vet ikke (%)” and “Snitt, %s”
  with `global_settings_set_language("nb")`), and
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  adds room for them. The values are also columns of the figure’s data,
  `.side_mean`, `.side_share_na`, `.side_mean_all` and so on, so a
  download of the data has them. See the section *Side columns* of
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  can now put the current survey cycle next to the previous one, for the
  questions that can be compared
  ([\#659](https://github.com/NIFU-NO/saros/issues/659)). With both
  cycles in `data`, `cycle_var` names the column of the cycle, such as
  the year, and `cycle_current` and `cycle_previous` its values; the
  rows of other cycles are left out. The cycle takes the place of
  `indep`: a bar for each cycle, the current on top, or with
  `cycle_display = "panel"` a panel for each; in a table the current
  cycle comes first. The hide rules are applied to each cycle on its
  own: before, with the cycle as `indep`, they counted the answers of
  both cycles together, so a group with 3 answers in one cycle and 15 in
  the other passed a threshold of 5. A question hidden in the current
  cycle is not shown. Its previous cycle is shown only when the question
  is in `cycle_comparable` (by default every question in `dep`) and
  passes the hide rules in the previous cycle too, for the crowd and for
  the crowds it follows, such as the target for the others. The rule is
  applied to each crowd of `crowd`. `side_columns = "change"` shows the
  change in the mean on the bar of the current cycle, and `"change_pp"`
  the change in percentage points in the categories of `sort_dep_by`,
  such as `".upper"`; the cell is empty when the previous cycle is not
  shown. The new `translations` entries `side_heading_change` and
  `side_heading_change_pp` head them (“Endring” and “Endring (%-poeng)”
  with `global_settings_set_language("nb")`). `dep_first_n`,
  `dep_last_n` and `sort_dep_reference` rank the questions by the
  current cycle. It works for `cat_plot_html`, `cat_table_html`,
  `cat_plot_docx` and `cat_table_docx`, and with survey data; `indep`
  cannot be used with it. See the section *Survey cycles* of
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  has a new crowd, `"parent"`: the rest of the unit above the target,
  such as the other programmes of the target’s institution
  ([\#658](https://github.com/NIFU-NO/saros/issues/658)).
  `mesos_parent_var` names the column with the parent of each group of
  `mesos_var`, and the parent of the target is looked up in the data, so
  the same chunk works for every group. By default the parent leaves out
  the target, like `"others"` within the parent;
  `parent_includes_target = TRUE` makes it the parent as a whole. A
  group whose rows have more than one parent, or none, is an error. The
  parent follows the target as the others do: what is hidden for the
  target is hidden for the parent, also when `crowd` does not ask for
  the target. `makeme(crowd = c("target", "parent", "all"))` returns one
  output for each, labelled by the new `translations` entry
  `crowd_parent` (“Parent”; “Overordnet enhet” with
  `global_settings_set_language("nb")`), and
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  takes `crowd = "parent"` with the same two new arguments.
- `makeme(type = "int_table_html")` now takes ordered factors, for a
  results table of scale questions in one call
  ([\#656](https://github.com/NIFU-NO/saros/issues/656)). The statistics
  are of the level codes, without the categories of
  `categories_treated_as_na`, which get a column each with the number of
  answers in them, headed by the category. `N_missing` is then the
  answers that are `NA`. The new argument `table_columns` chooses the
  columns and their order,
  e.g. `table_columns = c("mean", "sd", "n_valid", "categories_treated_as_na")`;
  by default the table has all of them. The hide rules hide the
  questions one by one, as in the figures. A factor that is not ordered
  still gives an error, which now says how to make it ordered.
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  has two new hide rules that look at how the answers are spread across
  units, such as the study programmes of an institution
  ([\#664](https://github.com/NIFU-NO/saros/issues/664)).
  `hide_for_crowd_if_units_below` hides a variable for a crowd when
  fewer units than this have answered it, and
  `hide_for_crowd_if_unit_coverage_below` when the share of the crowd’s
  units that have answered it is below the limit. The units are in the
  column `hide_coverage_unit_var`; a unit counts from
  `hide_coverage_unit_min_n` valid answers (default 1).
  `hide_coverage_units` gives the number of units in each group of
  `mesos_var` as a data frame, so that units without any respondents
  count too; without it, the units of a crowd are those among its
  respondents. The rules are off in the reports of the units themselves
  (`mesos_var` is `hide_coverage_unit_var`), and, like the other
  thresholds, can be limited to some questions
  ([\#662](https://github.com/NIFU-NO/saros/issues/662)).
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  has a new hide rule based on a share,
  `hide_for_crowd_if_valid_prop_below`
  ([\#663](https://github.com/NIFU-NO/saros/issues/663)). A variable is
  hidden for a crowd when the answers to it, divided by the number who
  could have answered, are below the share, compared without rounding.
  `hide_prop_numerator` counts the valid answers (the default; not `NA`
  and not in `categories_treated_as_na`) or all answers that are not
  `NA`. `hide_prop_denominator` is `"asked"` (the default: the
  respondents of the crowd who answered at least one of the dependent
  variables of the call), `"respondents"` (all respondents of the
  crowd), or a data frame with the size of each group of `mesos_var`,
  such as the number of registered students. A group in the data without
  a size is an error that names it. Like the other thresholds, the share
  can differ between questions
  ([\#662](https://github.com/NIFU-NO/saros/issues/662)),
  e.g. `hide_for_crowd_if_valid_prop_below = c(follow_up = 0.5, 0)`, and
  the hide log ([\#665](https://github.com/NIFU-NO/saros/issues/665))
  records the share observed.
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  can now keep a log of the questions that the `hide_for_crowd_if_*`
  rules hide when a report is rendered
  ([\#665](https://github.com/NIFU-NO/saros/issues/665)). Set a folder
  with
  `global_settings_set(new = list(hide_log = "logs"), fn_name = "makeme")`,
  and every rendered document writes `logs/<document>.csv`, with a row
  for each hidden question and crowd: the document and chunk, the
  variable and its label, `mesos_var`, `mesos_group` and the crowd, and
  the rule that hid it with its threshold and the value observed.
  `hide_log_columns` adds columns of your own, such as the survey cycle.
  The new function
  [`read_hide_log()`](https://nifu-no.github.io/saros/dev/reference/read_hide_log.md)
  reads the folder into one table. The first call of a render replaces
  the document’s file, so rendering again adds no duplicates, and
  documents rendered at the same time write to files of their own. A
  relative folder is taken from the folder of the Quarto project, and a
  folder inside the project’s output folder is an error, as the log has
  the values that the rules keep from the readers. Calls at the console
  write nothing. See the section *Hide log* of
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
- The texts that
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  shows the reader in English can now be translated. `translations` has
  new entries for the headings of the tooltip of `cat_plot_html` and of
  the text shown on click (`tooltip_*`, `onclick_dep_name`,
  `onclick_indep_name`), for the label and tooltip of `int_plot_html`
  (`int_plot_label`, `int_plot_tooltip`), for the column headings of
  `int_table_html` (`table_heading_n`, `table_heading_mean` and so on),
  for the total group of `int_table_html` (`totals_name`, which was read
  but not listed) and for the heading of the column of the questions in
  the tables (`table_heading_variable`). Their defaults are the English
  texts used so far, and `table_heading_variable = NA` keeps that
  column’s internal name, such as `.variable_label`, so output is
  unchanged until a text is set. The new
  `global_settings_set_language("nb")` sets every text for the reader to
  Norwegian bokmål in one call: these entries and the other texts of
  `translations`, the decimal comma, the link text of
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  and the sentences of
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md).
  `global_settings_set_language("en")` sets the same settings back to
  their defaults, and other global settings are kept
  ([\#666](https://github.com/NIFU-NO/saros/issues/666))
- The thresholds of the `hide_for_crowd_if_*` rules of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  can now differ between questions. Each of
  `hide_for_crowd_if_valid_n_below`,
  `hide_for_crowd_if_category_k_below`,
  `hide_for_crowd_if_category_n_below` and
  `hide_for_crowd_if_cell_n_below` takes a whole number, as before, or
  whole numbers named by variable with at most one value without a name
  for the others:
  `hide_for_crowd_if_valid_n_below = c(follow_up_1 = 20, 5)`. Without a
  value without a name, the variables not named get the default. A
  follow-up question that only some respondents get can now have its own
  threshold without splitting its battery over several calls, and so
  over several figures. A name that is not a column of the data is an
  error, so that a typing error does not switch a rule off; a column
  that is not in `dep` is ignored, so that the thresholds of a whole
  report can be set once with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  ([\#662](https://github.com/NIFU-NO/saros/issues/662))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  has a new argument `record_hidden`, and saros a new function
  [`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md).
  With `record_hidden = TRUE` the result of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  carries a record of the dependent variables that each crowd does not
  show, whether a `hide_for_crowd_if_*` rule hid them or the crowd had
  no answers to them.
  [`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md)
  turns the record into a note for the reader:
  `translations$hidden_note` when nothing is shown, and a line that
  names the questions not shown, by the part of their label after
  `label_separator`, when some are
  (`translations$hidden_note_some_prefix` and
  `translations$hidden_note_some_suffix`). A report can then say why a
  figure or table is missing or lacks some of its questions, where it
  showed a caption with nothing under it. The note never states a number
  of answers. With the default, `FALSE`, the result is exactly what it
  was ([\#668](https://github.com/NIFU-NO/saros/issues/668))

### Bug Fixes

- [`?quarto_pdf_post_render`](https://nifu-no.github.io/saros/dev/reference/quarto_pdf_post_render.md)
  now gives a line for `post-render` in `_quarto.yml` that also works on
  Windows ([\#782](https://github.com/NIFU-NO/saros/issues/782)). With
  the line it gave, `"Rscript -e 'saros::quarto_pdf_post_render()'"`, R
  on Windows took the code as a string and printed it, so the PDF files
  got no titles, without an error. Write
  `Rscript -e "saros::quarto_pdf_post_render()"`, with double quotes
  around the code.
- [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  for `cat_plot_html` and `int_plot_html` now returns an empty data
  frame when there is nothing to draw, as
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  does and the Word types do since
  [\#736](https://github.com/NIFU-NO/saros/issues/736)
  ([\#770](https://github.com/NIFU-NO/saros/issues/770)).
  `cat_plot_html` stopped with “missing value where TRUE/FALSE needed”
  for a summary without rows, and `int_plot_html` with “argument `width`
  should be a non-empty vector” for data without rows.
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  returns an empty data frame before it gets that far, so its output is
  unchanged.
- `get_fig_title_suffix_from_ggplot(save = NULL)` now says that `NULL`
  was supplied. It stopped, as it should, but said “You supplied a
  list”: with `save` absent, the check read `save_fns`
  ([\#756](https://github.com/NIFU-NO/saros/issues/756)).
  [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  for `chr_table_html` and `chr_table_docx`, called directly with
  `data_summary` and without `data`, no longer reads the summary as the
  data.
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  always passes `data`, and its output is unchanged.
- [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  for `cat_plot_docx` and `int_plot_docx` now returns an empty data
  frame when there is nothing to draw, and with `docx_path` writes an
  empty Word document, as the Word tables do
  ([\#736](https://github.com/NIFU-NO/saros/issues/736)).
  `cat_plot_docx` stopped with “missing value where TRUE/FALSE needed”
  for a summary without rows, and `int_plot_docx` with “argument `width`
  should be a non-empty vector” for data without rows.
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  returns an empty data frame before it gets that far, so its output is
  unchanged.
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  no longer writes a hide log when `hide_log_columns` is set without
  `hide_log`. While a document was rendered,
  `makeme(hide_log_columns = list(cycle = "2025"))` wrote the log to a
  folder named after the value, `2025/` in the Quarto project:
  `hide_log` was not set, and `args$hide_log` matched `hide_log_columns`
  by partial matching. The log is now written only when `hide_log` is
  set ([\#753](https://github.com/NIFU-NO/saros/issues/753))
- `makeme(type = "sigtest_table_html")` now names the test of a
  categorical `dep` against a categorical `indep` “Chi-squared Test of
  Independence” in the `.bi_test` column. It was “Chi-squared
  Goodness-of-Fit Test”, but the test is Pearson’s chi-squared test of
  independence on the cross-table; its p-value is unchanged. Without
  `indep`, the test of one variable against equal proportions is a
  goodness-of-fit test and keeps that name. Code that looks for the old
  name in `.bi_test` must use the new one
  ([\#738](https://github.com/NIFU-NO/saros/issues/738))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  no longer stops when `indep` is an ordered factor and `totals = TRUE`,
  as in `makeme(d, dep = b_1:b_2, indep = ord, totals = TRUE)` where
  `d$ord` is `factor(d$x1_sex, ordered = TRUE)`. Every categorical type
  stopped with
  `` Can't combine `..1$ord` <ordered<...>> and `..2$ord` <ordered<...>> ``:
  the rows copied into the total group had the levels of the groups and
  of the total, the other rows only those of the groups. Both now have
  the levels of the groups in their order, then the total, and the
  output is that of an unordered `indep` except that the groups keep
  their order ([\#733](https://github.com/NIFU-NO/saros/issues/733))
- `makeme(type = "sigtest_table_html")` no longer stops when a numeric
  or ordered `dep` has a missing answer. With `showNA = "ifany"`, the
  default, or `"always"`, the statistics did not skip missing answers,
  and the call stopped with `` Can't compute column `iqr` `` and
  `missing values and NaN's not allowed if 'na.rm' is FALSE`. The
  statistics now skip missing answers, as they did with
  `showNA = "never"`, and `n_miss` counts them. `showNA` still decides
  whether the respondents with a missing `indep` are shown as a group of
  their own. Calls that ran before give the same output
  ([\#734](https://github.com/NIFU-NO/saros/issues/734))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  now says why it stops when `indep` is not a factor or a character
  vector. A numeric `dep` with a numeric `indep`, as in
  `makeme(ex_survey, dep = c_1, indep = c_2)`, stopped with
  `You have provided a mix of categorical and continuous variables`, and
  a categorical `dep` with a numeric or logical `indep` stopped with
  `` `f` must be a factor or character vector `` from forcats. The error
  now names the variables and their classes, says that plots of two
  numeric variables are planned
  ([\#344](https://github.com/NIFU-NO/saros/issues/344)), and suggests
  making `indep` a factor with
  [`factor()`](https://rdrr.io/r/base/factor.html) or
  [`cut()`](https://rdrr.io/r/base/cut.html).
  `type = "sigtest_table_html"` with two numeric variables stops with an
  error that points to
  [\#718](https://github.com/NIFU-NO/saros/issues/718). Calls that ran
  before still run
  ([\#716](https://github.com/NIFU-NO/saros/issues/716))
- [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  no longer fails after `options(saros = NULL)`. It laid `new` over the
  settings stored for the function, and when none were stored it stopped
  with `is.list(x) is not TRUE` from
  [`utils::modifyList()`](https://rdrr.io/r/utils/modifyList.html). It
  now lays `new` over the package defaults in that case, which
  [`global_settings_reset()`](https://nifu-no.github.io/saros/dev/reference/global_settings_reset.md)
  restores. The settings are stored when saros is loaded, so this
  happened only after something had cleared the option. One of the
  package’s own test files did so, and the test files that ran after it
  failed ([\#689](https://github.com/NIFU-NO/saros/issues/689))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  and the other functions that read
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  now take the value of an argument from the caller’s variable when a
  function has the same name. The arguments were evaluated in the frames
  of the call stack from the innermost out, and the innermost frames,
  inside saros, see every function on the search path. So inside a
  function, with ggplot2 attached, `translations = theme_set` passed
  ggplot2’s
  [`theme_set()`](https://ggplot2.tidyverse.org/reference/get_theme.html)
  and stopped with `You supplied a function`, `digits = round` stopped
  with `You supplied a primitive function`, and
  `make_link(df, folder = dir)` wrote the file to the working directory
  rather than to `dir`. An argument that accepts a function could take
  the wrong one without a message. At the top level the same calls
  worked. The arguments are now evaluated where the call was written,
  and other frames are tried only for an argument that cannot be
  evaluated there.
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  on a list now passes the values of its arguments on to the call for
  each element, not the expressions
  ([\#697](https://github.com/NIFU-NO/saros/issues/697))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  no longer stops with the error
  `Each row in x must match at most 1 row in y` when `sort_dep_by` is a
  single category and `indep` is set, as in
  `makeme(ex_survey, dep = p_1:p_4, indep = x1_sex, sort_dep_by = "Strongly agree")`.
  The questions are now sorted by the count of that category summed over
  the groups of `indep`, as they already were for several categories and
  are without `indep`
  ([\#695](https://github.com/NIFU-NO/saros/issues/695))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  now works with survey data, which
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  has listed as possible since 1.x. Every call with a `tbl_svy` from
  srvyr or a `survey.design` from survey stopped with
  `` `x` must be a vector, not a <tbl_svy> object ``, whatever the type:
  the variables were selected in the design as if it were a data frame.
  They are now selected, checked and counted for the
  `hide_for_crowd_if_*` rules in the design’s data frame, and the
  summaries come from the design. Proportions, means, medians and
  `data_label = "count"` are weighted; N, in the “Total (N)” column, in
  the `add_n_to_*` labels, in tooltips and in
  [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md),
  is the number of respondents, which the hide rules count too. With
  equal weights the output is that of the data frame. The types
  `"cat_plot_html"`, `"cat_table_html"`, `"cat_plot_docx"` and
  `"cat_table_docx"` support survey data; the others stop with an error
  that names these four. On the way, the survey summaries were fixed:
  with an independent variable every mean and median was `NA`; the
  median was the lower of the two middle values, and stopped on a group
  with one answer; a missing answer was a category of its own, `"NA"`,
  rather than `NA`; `totals = TRUE` was ignored; the labels of the
  variables were lost for crowds; and in a calibrated or PPS design the
  rows outside a crowd made empty groups and categories. srvyr 1.1.1 or
  later is needed ([\#685](https://github.com/NIFU-NO/saros/issues/685))
- [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  and
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  no longer warn when the `hide_for_crowd_if_*` rules leave fewer than
  two crowds.
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  then returns a named list with the plot of the one crowd that is left,
  or an empty data frame, and the two have nothing to compare or lay
  out. That is the rules working, yet they warned that two elements were
  needed, or that the input was empty, for every chunk of every small
  group in a report. They now return `fallback_string`, or nothing, in
  silence, as
  [`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md)
  already did for the empty data frame. Other input they cannot use,
  such as a single plot, an unnamed list of one or an empty list, still
  warns. The warnings of
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  read `Returning .` when `fallback_string` was empty, its default, and
  now name `fallback_string`
  ([\#654](https://github.com/NIFU-NO/saros/issues/654))

### Documentation

- *Choosing thresholds*, in the article *Reporting on one group* and in
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  now covers sensitive questions, such as those on bullying
  ([\#780](https://github.com/NIFU-NO/saros/issues/780)). It suggests at
  least 30 respondents for them, says what that number rests on, and
  shows how to list the questions once and use the list in each
  threshold.
- The article *Reporting on one group* and
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  have a new section, *Choosing thresholds*
  ([\#516](https://github.com/NIFU-NO/saros/issues/516)). It suggests at
  least 10 respondents in a group and 3 in a cell for public reports,
  sums up the rules of statistical offices, archives and school
  authorities, with sources, and says what the hide rules do not cover.
  The defaults are unchanged: only a question to which everyone in the
  crowd gave the same answer is hidden.
- [`vignette("for_readers")`](https://nifu-no.github.io/saros/dev/articles/for_readers.md)
  now has its text
  ([\#771](https://github.com/NIFU-NO/saros/issues/771)). It is for
  readers of a report made with saros: what the figures and tables show,
  what the tooltips, the highlighting, a click and the toolbar of the
  web version give, the box plots of numbers, the N in the captions, why
  some results are not shown, the reports for one group, and the Word
  and PDF versions. Its figures and tables are made when the vignette is
  built.
- [`vignette("for_developers")`](https://nifu-no.github.io/saros/dev/articles/for_developers.md)
  now has its text
  ([\#334](https://github.com/NIFU-NO/saros/issues/334)). It describes
  what
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  does between the call and the output, how a method of
  [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  adds a `type`, with what the method gets in `...`, `data` and
  `data_summary`, how global settings work, and how to contribute. Its
  examples run when the vignette is built.
- The label of `ex_survey$b_1` now spells the city Beijing, not “Bejing”
  ([\#744](https://github.com/NIFU-NO/saros/issues/744)). Figures and
  tables made from `ex_survey`, as in the examples and articles, show
  the new spelling.
- [`?get_fig_title_suffix_from_ggplot`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  no longer gives the defaults of `file_suffixes` and `link_prefixes`
  twice ([\#743](https://github.com/NIFU-NO/saros/issues/743)).
- New article on the website, “Comparing groups, questions and survey
  cycles”. It covers the comparisons that 2.x adds to
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md):
  `side_columns`, the crowd `"parent"`, `dep_first_n` and `dep_last_n`,
  `sort_dep_reference`, the survey cycles (`cycle_var` and the arguments
  that go with it), the theme scores of `theme_table_html` and
  `theme_plot_html`, and
  [`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md).
  Its examples run when the site is built
  ([\#334](https://github.com/NIFU-NO/saros/issues/334))
- [`?make_link`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  now states the defaults of
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md):
  `folder` and `file_prefix` are `NULL`, `file_suffix` is `".csv"` and
  `link_prefix` is `"[download figure data]("`. It stated `"."`, `""`,
  `""` (in a description shared with `file_suffix`) and
  `"[download data]("`, and gave `link_prefix`’s default for
  `link_suffix` as well. Each argument now has a description of its own,
  and the page says what `NULL` does. Two internal functions,
  `get_colour_set()` and
  [`summarize_cat_cat_data()`](https://nifu-no.github.io/saros/dev/reference/summarize_cat_cat_data.md),
  inherited descriptions from
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  for `colour_2nd_binary_cat`, `sort_by`, `sort_dep_by` and `descend`,
  whose defaults differ from theirs, and now describe them themselves.
  The test that [\#648](https://github.com/NIFU-NO/saros/issues/648)
  added for
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  now compares the stated defaults of every help page with the function
  ([\#673](https://github.com/NIFU-NO/saros/issues/673))
- The examples run. Fourteen help pages had theirs in `\dontrun{}`,
  which R CMD check skips, and two of those were wrong:
  [`?get_fig_title_suffix_from_ggplot`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  passed `link_prefix =`, which stops with
  `Vectorized parameters must have equal lengths`, and
  [`?crowd_plots_as_docx`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_docx.md)
  named a template and styles that do not exist. They now write to
  temporary files and folders.
  [`?crowd_plots_as_tabset`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  keeps `\dontrun{}`, with the reason: outside a Quarto render it writes
  figures into the working directory.
  [`?get_data_label_opts`](https://nifu-no.github.io/saros/dev/reference/get_data_label_opts.md),
  [`?make_content`](https://nifu-no.github.io/saros/dev/reference/make_content.md),
  [`?make_link.list`](https://nifu-no.github.io/saros/dev/reference/make_link.list.md)
  and
  [`?ex_survey`](https://nifu-no.github.io/saros/dev/reference/ex_survey.md)
  have examples for the first time, so every exported topic has one, and
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  shows the arguments that 2.x adds: `side_columns`, the survey cycles,
  `themes`, `dep_first_n`, `sort_dep_reference`, the unit coverage
  rules, `hide_log` and survey designs.
  [`?global_settings_set`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  and
  [`?ggsaver`](https://nifu-no.github.io/saros/dev/reference/ggsaver.md)
  reset the settings they change.
  [`?ex_survey`](https://nifu-no.github.io/saros/dev/reference/ex_survey.md)
  gives the size of the data, 300 rows and 32 variables, and the names
  of its independent variables
  ([\#713](https://github.com/NIFU-NO/saros/issues/713))

### Internal Improvements

- The columns of a summary are listed once, in
  [`summary_columns()`](https://nifu-no.github.io/saros/dev/reference/summary_columns.md),
  with their types and order. They were listed in three places:
  `.saros.env$summary_data_sort2`, `crosstable_empty_output()` and
  `crosstable_finalize_output()`. The new internal
  [`new_saros_summary()`](https://nifu-no.github.io/saros/dev/reference/new_saros_summary.md)
  gives a summary those columns, fills in the missing ones with `NA` of
  their type, and records the independent variables in the attribute
  `saros_indep`.
  [`get_indep_col_names()`](https://nifu-no.github.io/saros/dev/reference/get_indep_col_names.md)
  takes the independent variables from that record while they are all
  columns of the data, so a column added to a summary later is no longer
  taken for one. Tables, and the values of plot data, are unchanged; the
  data of a categorical plot now carries the attribute
  ([\#714](https://github.com/NIFU-NO/saros/issues/714))
- Tests now cover the Word table types `cat_table_docx` and
  `chr_table_docx`: the table they return, the rdocx object with
  `docx_return_object = FALSE`, the file written with `path`, and a call
  that leaves no rows. They also cover the branches of
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  that guess the plot type, skip an element that is not a plot, set
  `fig_height` and break pages, and the labels
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  blanks for the unchecked category of a checkbox plot
  ([\#712](https://github.com/NIFU-NO/saros/issues/712))
- Removed internal code that nothing called, with its tests:
  `get_colour_set()` and `get_colour_palette()`, and the
  `check_colour_palette()` and `get_remaining_colours()` that only they
  used; `evaluate_variable_selection()`, `initialize_arguments()`,
  `process_crowd_settings()` and `rename_crowd_outputs()`, whose work
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  does inline; `post_process_makeme_data()` and the
  `process_binary_category_colors()` that only it used;
  `get_block_caption()`, `get_docx_height()` and
  `validate_summary_data_cols()`; and the set `".spread"` of the
  internal
  [`subset_vector()`](https://nifu-no.github.io/saros/dev/reference/subset_vector.md),
  which only `get_remaining_colours()` asked for.
  `inst/extdata/ex_survey.RDS`, which nothing read, is gone; the data
  set is `ex_survey`, as before. haven, readr and readxl are no longer
  in Suggests, since nothing used them, and scales moved from Suggests
  to Imports, since
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  and
  [`ggsaver()`](https://nifu-no.github.io/saros/dev/reference/ggsaver.md)
  call it without checking that it is installed. ggplot2 already imports
  scales, so this installs nothing new. Files renamed:
  `simple_desciptives.R` to `simple_descriptives.R`, and the helper
  files to `utils_girafe.R`, `utils_table.R` and `utils_sorting.R`;
  [`get_data_label_opts()`](https://nifu-no.github.io/saros/dev/reference/get_data_label_opts.md)
  and
  [`get_dep_label_prefix()`](https://nifu-no.github.io/saros/dev/reference/get_dep_label_prefix.md)
  moved out of `globals.R` and `utils.R` into files of their own
  ([\#711](https://github.com/NIFU-NO/saros/issues/711))
- A benchmark script, `bench/makeme.R`, times
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  on `ex_survey` repeated to 300, 50 000 and, with `--large`, 500 000
  rows, and with `--wide` also with 300 unused columns. It loads the
  working tree, so a change can be timed before and after. It is not
  part of the package build
  ([\#709](https://github.com/NIFU-NO/saros/issues/709))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  is faster on small data: it formats the texts of its argument checks,
  such as `one of "ifany", "always", or "never"`, only when a check
  fails. It formatted all eleven with
  [`cli::format_inline()`](https://cli.r-lib.org/reference/format_inline.html)
  on every call. Measured with `bench/makeme.R`, a call now takes 0.2 to
  0.4 seconds less: 40 to 75 % of its time on `ex_survey` (300 rows),
  and 30 to 40 % on 50 000 rows. The error messages are unchanged
  ([\#708](https://github.com/NIFU-NO/saros/issues/708))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  is faster on large data with numeric variables. The
  `hide_for_crowd_if_*` rules counted the answers with
  [`table()`](https://rdrr.io/r/base/table.html), which writes each
  answer as text, once for the categories and once for each independent
  variable. They now write only the different answers, count them with
  [`tabulate()`](https://rdrr.io/r/base/tabulate.html), and work out the
  categories of each independent variable once. Measured with
  `bench/makeme.R`, `int_table_html` for two numeric variables took 6.3
  seconds on 500 000 rows and takes 0.6, and on 50 000 rows 0.75 seconds
  and now 0.3. The variables hidden, and the values in the hide log, are
  unchanged ([\#709](https://github.com/NIFU-NO/saros/issues/709))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  is faster on large data with categorical variables. `crosstable()`
  grouped the rows of each variable with
  [`stats::aggregate()`](https://rdrr.io/r/stats/aggregate.html) four
  times, which pastes a string for each row to group them; it now groups
  them with a number for each combination, and copies only the columns
  it uses. The summaries are unchanged. `crosstable()` itself takes a
  third to a half of the time it took on 50 000 and 500 000 rows.
  Measured with `bench/makeme.R`, most categorical calls take 20 to 45 %
  less on those sizes, and the call with three crowds 4 to 17 % less.
  Calls on 300 rows take as long as before
  ([\#709](https://github.com/NIFU-NO/saros/issues/709))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  is faster on data with many columns. `keep_cols()`,
  `simple_descriptives()`, the totals of `crosstable()` and
  `sigtest_table_html` filtered rows with `[`, which copies every column
  of the data, once for each crowd, variable or pair of variables. They
  now keep only the columns they read. With 300 unused columns on 50 000
  rows, `int_table_html` took 0.54 seconds and takes 0.17, and
  `sigtest_table_html` 2.4 and now 0.9; measured with
  `bench/makeme.R --wide`, the other calls take 15 to 30 % less. The
  output is unchanged. Each crowd still gets all the columns of the
  data, since a
  [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  method may read any of them
  ([\#709](https://github.com/NIFU-NO/saros/issues/709))

## saros 1.6.3

### Bug Fixes

- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  now returns a list whenever it is asked for several crowds. It used to
  return the plot or table itself when the `hide_for_crowd_if_*` rules
  left a single crowd with something to show, so the shape of the result
  depended on the data. Code written for a list of crowds then failed
  for some groups and not for others:
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  stopped with `` `plot_list` must be a list ``,
  [`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md)
  wrote one tab per column of the table, and a loop over
  [`names()`](https://rdrr.io/r/base/names.html) of the result ran over
  the columns of a table, or over nothing for a plot. The chunks that
  saros.base drafts for a mesos report ask for the target and the others
  and expect a list, so the chapter of a group whose comparison group
  fell under a threshold stopped in Quarto, or lost its figures without
  a message. **A call for several crowds that used to return a single
  plot or table now returns a list with that one element**, named after
  its crowd as in a list of several. `simplify_output = TRUE` still
  returns the output itself for a call that asks for one crowd, which is
  the default `crowd = "all"`. A call that leaves no crowd with anything
  to show returns an empty data frame, as before
  ([\#645](https://github.com/NIFU-NO/saros/issues/645))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  now stops when an argument fails validation. It used to warn
  `` `digits` is invalid (...). Using default: 0 `` and then use the
  invalid value all the same: `validate_makeme_options()` returned the
  arguments with the default filled in, and its only caller discarded
  them. The result was wrong output behind a warning that claimed
  otherwise, or an unrelated error further on. `digits = 1.5` printed
  141.2 for 46 %, `hide_for_crowd_if_valid_n_below = "ten"` returned an
  empty data frame, `hide_label_if_prop_below = 5` drew a plot without
  data labels, and `digits = "two"` stopped with
  `invalid format '%.two'`. The error names the argument, says what it
  must be and what was supplied, and points to
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  in case the value is not in the call. **A call with an invalid
  argument that still returned something now fails.** That includes a
  value that only just misses its rule, such as a font size of `8.5`
  where a whole number is required. The documented default of
  `hide_label_if_prop_below` is corrected from `NULL`, which was never
  accepted, to `0.01`
  ([\#641](https://github.com/NIFU-NO/saros/issues/641))
- Twelve more arguments of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  are now checked, and a value of the wrong kind stops the call with the
  error of [\#641](https://github.com/NIFU-NO/saros/issues/641). They
  had no rule, so such a value was taken as `FALSE` or passed on until
  something else failed: `add_n_to_dep_label = "yes"` drew no N,
  `docx_return_object = "yes"` returned a Word document where a chart
  was asked for, `x_axis_label_width = "wide"` returned a plot that
  failed only when it was drawn, and `docx_template = 5` stopped in
  officer with `$ operator is invalid for atomic vectors`. The eight
  flags `add_n_to_dep_label`, `add_n_to_indep_label`, `descend_indep`,
  `hide_indep_cat_for_all_crowds_if_hidden_for_crowd`,
  `error_on_duplicates`, `html_interactive`, `inverse` and
  `docx_return_object` must be `TRUE` or `FALSE`. `x_axis_label_width`
  must be a whole number from 0 to 200, as `strip_width` already had to
  be. `categories_treated_as_na` must be `NULL` or a character vector,
  `colour_2nd_binary_cat` `NULL` or a single colour, and `docx_template`
  `NULL`, a path or an rdocx object; the file is not looked for, so a
  template set globally does not stop HTML output. `sort_dep_by`,
  `sort_indep_by` and `sort_by` were already checked where they are
  used. **A call with such a value that returned something now fails**,
  as one with a value set by
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  does ([\#651](https://github.com/NIFU-NO/saros/issues/651))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  no longer drops the entries of `translations` that a call leaves out.
  A list given in the call replaced the whole default list, so every
  entry it did not name became `NULL`. Depending on the output type that
  was an error that did not mention `translations`
  (`` `.fn` must return a character vector, not NULL `` for a table,
  `` `level` must be a single string or `NA`, not `NULL` `` with
  `totals = TRUE`), or text that went missing (`Budapest300` instead of
  `Budapest (N = 300)` with `add_n_to_dep_label = TRUE`). The list in
  the call is now laid over the one set with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
  and that over the defaults, entry by entry, so it only needs the
  entries you want to change. This is how
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  has always merged the same list. **A call that named some entries and
  did not fail now gets the defaults for the rest.** In particular, with
  several crowds, a crowd left out of the list is named `Target`,
  `Others` or `All` in the output rather than `target`, `others` or
  `all`; name it in `translations` to keep the lower-case name. A call
  that gives the whole list is unchanged
  ([\#637](https://github.com/NIFU-NO/saros/issues/637))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  now uses `mesos_var` and `mesos_group` when they are set with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md).
  Both passed validation, and the `hide_for_crowd_if_*` rules were
  computed from them, but the rows were filtered with the arguments as
  written in the call. With the group set globally those were `NULL`, so
  every call with `crowd = "target"` or `crowd = "others"` stopped with
  `Invalid argument combination` from the internal `makeme_keep_rows()`.
  A report for one institution can now set its group once, from the
  document’s `params`, instead of repeating it in every chunk. A value
  given in the call still takes precedence over the global one
  ([\#638](https://github.com/NIFU-NO/saros/issues/638))
- [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  no longer ignores `mesos_var` and `mesos_group`. It passed them on to
  the internal
  [`n_rng()`](https://nifu-no.github.io/saros/dev/reference/n_rng.md)
  but never a crowd, and
  [`n_rng()`](https://nifu-no.github.io/saros/dev/reference/n_rng.md)
  counted `crowd = "all"` by default, so every row was counted whatever
  the two arguments said: the N for one institution’s figure was that of
  all institutions.
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  now has a `crowd` argument, one of `"target"`, `"others"` and `"all"`.
  Left at its default `NULL`, it is `"target"` when `mesos_group` is
  given and `"all"` when it is not, so a call that names a group now
  counts that group, as `makeme(crowd = "target")` draws it, and a call
  without one is unchanged. A crowd that cannot be identified is an
  error instead of a count of everyone, or of no one: `mesos_group`
  without `mesos_var`, `"target"` or `"others"` without both, a
  `mesos_var` that is not in the data (which used to return `"0"`), or a
  `crowd` that is none of the three. `crowd` can also be set with
  `global_settings_set(fn_name = "n_range")`. **This changes the result
  for anyone already passing `mesos_var` and `mesos_group` to
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)**,
  from the N of the whole data to the N of the target group; pass
  `crowd = "all"` to keep the former
  ([\#634](https://github.com/NIFU-NO/saros/issues/634))
- `global_settings_set(fn_name = "n_range")` now changes what
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  does.
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  reads the settings stored under the name of the internal
  [`n_rng()`](https://nifu-no.github.io/saros/dev/reference/n_rng.md),
  so settings set for `"n_range"` were accepted and never read.
  `"n_range"` and `"n_rng"` are now two names for the same settings,
  which
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  and
  [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  read; a project that set them as `"n_rng"` keeps them. A `fn_name`
  that names no settings is now an error that lists the names there are,
  in
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
  [`global_settings_get()`](https://nifu-no.github.io/saros/dev/reference/global_settings_get.md)
  and
  [`global_settings_reset()`](https://nifu-no.github.io/saros/dev/reference/global_settings_reset.md).
  It used to fail in
  [`utils::modifyList()`](https://rdrr.io/r/utils/modifyList.html) with
  `is.list(x) is not TRUE`, to give `NULL`, and to be reported as reset,
  in that order.
  [`?global_settings_set`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  now lists every name; it listed three of them
  ([\#652](https://github.com/NIFU-NO/saros/issues/652))
- [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  no longer reports the opposite of the data for a single-variable plot
  made with `add_n_to_dep_label = TRUE`. Under the default
  `hide_axis_text_if_single_variable = TRUE`, hiding the label copied
  the N-suffixed label over `.variable_label_original`, the key the
  crowds are joined on, so `"Bejing (N = 66)"` in the target matched
  nothing among `"Bejing (N = 234)"` in the others: their proportion was
  read as 0 and the text said the target was higher where it was lower.
  Hiding now keeps the pre-suffix label that `add_n_to_label()` stored,
  as [\#554](https://github.com/NIFU-NO/saros/issues/554) intended.
  Relatedly,
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  took the mere presence of that column to mean the label was hidden, so
  `add_n_to_dep_label = TRUE` alone shrank single-variable figures whose
  label was drawn. Whether the label is drawn is now recorded on the
  plot by
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  and read from there, overriding the
  `hide_axis_text_if_single_variable` setting of
  [`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md),
  which need not match the one the plot was made with. **This changes
  the height of single-variable `cat_plot_html` and `cat_plot_docx`
  figures with an independent variable under the package defaults**:
  their label strip is left out, and they are now sized that way, as
  NIFU’s shared settings already did. Conversely, `int_plot_html` with
  an independent variable always draws the label and is no longer shrunk
  when the setting says otherwise
  ([\#624](https://github.com/NIFU-NO/saros/issues/624))
- `crowd = c("target", "others")` no longer shows a variable for the
  others when it is hidden for the target. Each crowd was filtered on
  its own, so a variable the `hide_for_crowd_if_*` rules removed for a
  small target group – too few respondents, a single category used –
  still appeared under the others: a comparison with nothing to compare
  against, and one that, next to an `all` output, lets a reader recover
  the target’s hidden result by subtraction. The others-output now
  follows the target-output by itself, whether or not
  `hide_for_all_crowds_if_hidden_for_crowd = "target"` is set; that
  argument is still what extends the rule to `all`. **This hides output
  that was previously shown**: in a target-and-others report, a variable
  the target could not show no longer appears for the others either
  ([\#622](https://github.com/NIFU-NO/saros/issues/622))
- The crowd helpers no longer give wrong output for input they cannot
  use. They take a named list with one output for each crowd, and
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  returns the output itself when it is asked for one crowd, so passing
  that on is an easy mistake. Given one table,
  [`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md)
  made a tab for each column; given one Word chart,
  [`crowd_plots_as_docx()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_docx.md)
  warned once for each field of the chart and wrote an empty file, and
  [`crowd_output()`](https://nifu-no.github.io/saros/dev/reference/crowd_output.md)
  took the chart for a table and stopped in officer with
  `is.data.frame(x) is not TRUE`. A single table, data frame or chart to
  [`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md),
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md),
  [`crowd_plots_as_officer()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_officer.md),
  [`crowd_plots_as_docx()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_docx.md)
  and
  [`crowd_output()`](https://nifu-no.github.io/saros/dev/reference/crowd_output.md)
  is now an error that says how to get a list, as a single plot to
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  already was.
  [`crowd_output()`](https://nifu-no.github.io/saros/dev/reference/crowd_output.md)
  still writes a single data frame to a Word file. A list with an
  element without a name, which the two tabset helpers printed nothing
  for, is now an error that says which element. A name that occurs twice
  now shows each output under its own heading, where it showed the first
  one twice. The empty data frame that
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  returns when no crowd has anything to show still prints nothing
  ([\#650](https://github.com/NIFU-NO/saros/issues/650))
- `totals = TRUE` no longer doubles the N of the dependent variable.
  `crosstable_add_totals()` copies every respondent into the total
  group, and `.count_per_dep` summed the counts of all groups, the
  copies included, so 300 respondents became `"(N = 600)"` in the
  `add_n_to_dep_label` suffix and, since
  [\#621](https://github.com/NIFU-NO/saros/issues/621) made
  [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  read `.count_per_dep`, `N = 600` in the figure caption. With several
  independent variables, as `sigtest_table_*` allows, the data are
  copied once per variable and the count multiplied accordingly. The
  copies are now marked and left out, so `totals` adds a bar without
  changing the N, which again matches what
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  reports for the same data. The per-group counts, and with them the
  “Total (N)” column of `cat_table_*`, were always right
  ([\#625](https://github.com/NIFU-NO/saros/issues/625))
- [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md),
  and with it the captions that
  [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  and
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  build, now report the number of respondents behind each dependent
  variable (`.count_per_dep`) rather than the range of the bar-group
  sizes (`.count_per_indep_group`). With an independent variable the
  caption read e.g. `N = [149-151]` for a figure of 300 respondents, as
  though half the sample were missing; it now reads `N = 300`, which is
  what the data-based
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  has always returned for the same variables. Without an independent
  variable the two columns coincide, so nothing changes there. The N of
  each group belongs in the group’s label, via
  `add_n_to_indep_label = TRUE`, usable again now that
  [\#620](https://github.com/NIFU-NO/saros/issues/620) is fixed
  ([\#621](https://github.com/NIFU-NO/saros/issues/621))
- [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  no longer returns `0` for an `int_plot_html` of one variable without a
  variable label and without an independent variable, and the captions
  built from it no longer read `N = 0`. It counted the rows that had a
  value and a value for each column it took to be an independent
  variable, and it took every column it did not know for one. The plot
  of a single variable has a column `.variable_label_original`, which is
  `NA` in every row when the variable has no label, so no row was
  counted. Data without labels is the usual case outside a survey file:
  `makeme(mtcars, dep = mpg, type = "int_plot_html")` was captioned
  `N = 0` rather than `N = 32`. The independent variable is now
  identified by the same internal function as everywhere else since
  [\#620](https://github.com/NIFU-NO/saros/issues/620)
  ([\#647](https://github.com/NIFU-NO/saros/issues/647))
- `hide_for_all_crowds_if_hidden_for_crowd` is now validated.
  `validate_makeme_options()` checked an argument called
  `hide_for_all_if_hidden_for_crowd`, which does not exist, so any value
  was accepted – a number, or a typo such as `"targte"` that silently
  turned the rule off. The value must now be `NULL` or name crowds among
  `"target"`, `"others"` and `"all"`; anything else is an error, as for
  other invalid
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  arguments ([\#641](https://github.com/NIFU-NO/saros/issues/641)).
  Passing the misspelled name itself, which the
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  example used until
  [\#623](https://github.com/NIFU-NO/saros/issues/623) and which `...`
  swallowed without a trace, now warns and points to the right one
  ([\#627](https://github.com/NIFU-NO/saros/issues/627))
- `add_n_to_indep_label = TRUE` no longer drops the independent variable
  out of `cat_plot_html` and `cat_plot_docx`. `add_n_to_label()` keeps
  the pre-suffix labels in a `<indep>_original` companion column, and
  the independent variable was identified by excluding the standard
  summary columns from the data, so the companion passed for a second
  independent variable and the plot fell back to the layout for no
  `indep`: the item label on the axis and again in the strip, with no
  split by group. The same miscount made
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  abort with “only supports a single indep variable”. New internal
  [`get_indep_col_names()`](https://nifu-no.github.io/saros/dev/reference/get_indep_col_names.md)
  is now the one place that identifies the independent variable, and it
  leaves out the `_original` companions and `.value`
  ([\#620](https://github.com/NIFU-NO/saros/issues/620))
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  no longer returns empty output when
  `hide_for_all_crowds_if_hidden_for_crowd` names a crowd that is not in
  `crowd` while
  `hide_indep_cat_for_all_crowds_if_hidden_for_crowd = TRUE`. The
  categories of the independent variable that the named crowd kept
  decide what the other crowds may show, and a crowd that was never
  computed kept none, so every category was hidden. The likeliest way to
  meet this is a report that sets the flag to `"target"` globally for
  its mesos chunks and uses the default `crowd = "all"` elsewhere. Named
  crowds that were not computed are now ignored, as
  [`reorder_crowd_array()`](https://nifu-no.github.io/saros/dev/reference/reorder_crowd_array.md)
  already did ([\#628](https://github.com/NIFU-NO/saros/issues/628))
- `sort_indep_by = ".variable_label"` now orders the categories of the
  independent variable alphabetically, as
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  and
  [`vignette("sorting")`](https://nifu-no.github.io/saros/dev/articles/sorting.md)
  have always said and as `sort_dep_by = ".variable_label"` does for the
  dependent variables. [`rank()`](https://rdrr.io/r/base/rank.html) on a
  factor ranks by level code, so the key had been a silent duplicate of
  `".factor_order"`. The labels are compared as text, in the same
  C-locale collation the dependent side gets from
  [`dplyr::arrange()`](https://dplyr.tidyverse.org/reference/arrange.html),
  and an `NA` category stays last as it does under every other key;
  [`add_indep_order_int()`](https://nifu-no.github.io/saros/dev/reference/add_indep_order_int.md)
  uses the same helper, so the categorical and numeric paths still
  agree. **This changes the output order for anyone passing
  `sort_indep_by = ".variable_label"` with an independent variable whose
  levels are not already alphabetical**; `".factor_order"`, the default,
  is unchanged and gives what that key used to
  ([\#617](https://github.com/NIFU-NO/saros/issues/617))
- `sort_indep_by = ".variable_label"` combined with
  `descend_indep = TRUE` no longer returns a scrambled order instead of
  a reversed one.
  [`add_indep_order()`](https://nifu-no.github.io/saros/dev/reference/add_indep_order.md)
  built the order column with `order(-rank(x))`, but `.indep_order` is
  consumed as a per-row rank while
  [`order()`](https://rdrr.io/r/base/order.html) returns a permutation.
  The two coincide only when every category contributes the same number
  of rows to the summary, so the mistake cancelled out in the common
  case and surfaced whenever they did not – a group where nobody chose a
  given response, or `showNA = "ifany"` with missing values in only some
  groups. Ascending order was unaffected. That the same key ordered by
  factor level rather than alphabetically was a separate problem, fixed
  in this version; see the
  [\#617](https://github.com/NIFU-NO/saros/issues/617) entry above
  ([\#614](https://github.com/NIFU-NO/saros/issues/614))
- `sigtest_table_*` now accepts several `indep` variables when the
  dependent variable is numeric, as it already did for a categorical
  one. `summarize_int_cat_data()` passed the whole `indep` vector to
  `dplyr::bind_rows(.id = )`, which takes a single column name, and the
  list it stacked was unnamed anyway, so the call aborted. The blocks
  are now named and identified by a `.indep_name` column, with
  `.indep_order` computed within each, so `sort_indep_by` resolves
  separately per independent variable. `cat_*` and `int_*` continue to
  reject several `indep` variables with their existing message; only
  `sigtest_table_*` and `chr_table_html` support them
  ([\#613](https://github.com/NIFU-NO/saros/issues/613))
- `sort_indep_by` and `descend_indep` are no longer silently ignored
  when the dependent variable is numeric.
  [`generate_data_summary()`](https://nifu-no.github.io/saros/dev/reference/generate_data_summary.md)
  passed them to
  [`summarize_cat_cat_data()`](https://nifu-no.github.io/saros/dev/reference/summarize_cat_cat_data.md)
  but not to `summarize_int_cat_data()`, which never called the sorting
  machinery, so the summary carried no `.indep_order` and
  `int_table_html`, `int_plot_html` and `sigtest_table_html` all fell
  back to the independent variable’s factor levels – even for
  `descend_indep`, which is not a sort key at all. Ordering by
  `".count"`, `".count_per_indep_group"`, `".mean"` or `".median"` now
  works there, and matches the categorical path for every key whose
  meaning does not depend on the type of the dependent variable. The
  keys that need response categories (`".top"`, `".bottom"`, `".upper"`,
  `".lower"`, `".mid_upper"`, `".mid_lower"`, `".sum_value"`, and a
  vector of category labels) now raise an error naming the offending key
  and the supported alternatives, instead of being accepted and
  discarded. **Code that passed one of those keys with a numeric
  dependent variable will now stop rather than silently ignore it**
  ([\#608](https://github.com/NIFU-NO/saros/issues/608))
- Reordering the categories of an independent variable no longer drops
  its variable label. [`factor()`](https://rdrr.io/r/base/factor.html)
  returns a value carrying only `levels` and `class`, so the naive
  reorder discarded the `label` attribute that the plot titles read –
  the same attribute loss behind
  [\#603](https://github.com/NIFU-NO/saros/issues/603). New internal
  [`relevel_preserving_attributes()`](https://nifu-no.github.io/saros/dev/reference/relevel_preserving_attributes.md)
  copies back everything
  [`factor()`](https://rdrr.io/r/base/factor.html) does not set itself;
  it also fixes the same latent loss in the `sigtest_table_*` ordering
  added in [\#605](https://github.com/NIFU-NO/saros/issues/605)
  ([\#608](https://github.com/NIFU-NO/saros/issues/608))
- `sigtest_table_*` no longer emits
  `` Unknown or uninitialised column: `x` `` warnings when called
  without an `indep`. With no independent variable
  [`tidyr::expand_grid()`](https://tidyr.tidyverse.org/reference/expand_grid.html)
  produces no `x` column at all, and `$` warns once per access for a
  column a tibble does not have, where `[[` returns `NULL` silently.
  Both call sites already handled `NULL` correctly, so the output was
  never affected – but the noise scaled with the number of dependent
  variables, two warnings apiece
  ([\#609](https://github.com/NIFU-NO/saros/issues/609))
- `sigtest_table_*` now orders the categories of the independent
  variable the way every other content type does, and respects
  `sort_indep_by` and `descend_indep`. Previously its per-category
  columns came out in order of appearance in the data and
  `sort_indep_by` was ignored entirely – not even its documented default
  `".factor_order"` had any effect – so the same variable produced a
  different column order depending on how the input rows happened to be
  arranged, and merely introducing an `NA` could reshuffle the table.
  `simple_descriptives()` summarizes with `.by`, which groups in order
  of first appearance, and nothing re-sorted the result before the wide
  pivot took its column order from it. The order now comes from the same
  `.indep_order` that
  [`add_indep_order()`](https://nifu-no.github.io/saros/dev/reference/add_indep_order.md)
  computes for the other content types, so an ordered factor still takes
  precedence over `sort_indep_by`, an `NA` category still sorts last,
  and the long-format fallback is ordered on the same basis. Numeric
  dependent variables initially still fell back to the factor’s own
  levels here; that was lifted in
  [\#608](https://github.com/NIFU-NO/saros/issues/608), above. **This
  changes the column order of existing `sigtest_table_*` output**, which
  cannot be avoided while fixing the bug – the previous order was
  whatever `.by` happened to emit rather than a deliberate layout
  ([\#605](https://github.com/NIFU-NO/saros/issues/605))
- `sigtest_table_html` no longer aborts with
  `` Element `<indep>` doesn't exist `` when the independent variable
  contains `NA`. `simple_descriptives()` silently dropped the grouping
  variable once it had more than five distinct values, and
  [`unique()`](https://rdrr.io/r/base/unique.html) counted `NA` as one
  of them, so an `indep` with exactly five observed categories plus any
  missing value tripped that limit. The drop happened inside a loop and
  was invisible to the wide pivot that then asked for the column by
  name, which is why the abort was identical for every `showNA` setting.
  The limit is gone (see below), so the grouping survives however many
  missing values `indep` has. `showNA` still decides whether the `NA`
  group gets columns of its own
  ([\#603](https://github.com/NIFU-NO/saros/issues/603))
- The undocumented five-category limit on the independent variable has
  been removed, so `sigtest_table_html`, `int_table_html` and
  `int_plot_html` now honour an `indep` with any number of categories.
  Previously a six-category `indep` broke all three even with no `NA`
  present: the table types aborted and the plot failed at draw time,
  because the descriptives were silently computed without the grouping
  ([\#603](https://github.com/NIFU-NO/saros/issues/603))
- `sigtest_table_*` now respects `n_categories_limit` (default 12),
  falling back to a long-format table when the independent variable has
  more categories than that, instead of adding a set of columns per
  category without limit. `make_content.sigtest_table_html()` also
  renames its `Var 1`/`Var 2` columns before attaching the descriptives,
  so variables actually named `x` or `y` are no longer mangled into
  `x...2`/`x...6` ([\#603](https://github.com/NIFU-NO/saros/issues/603))
- `sort_dep_by` with a character vector of two or more category labels
  no longer sorts in the opposite direction to `descend`.
  [`calculate_sum_value_order()`](https://nifu-no.github.io/saros/dev/reference/calculate_sum_value_order.md)
  negated the flag, so a multi-label sort ordered ascending under the
  default `descend = TRUE` while the single-label form ordered
  descending. **This changes the output order for anyone currently
  passing a multi-element `sort_dep_by`**
  ([\#599](https://github.com/NIFU-NO/saros/issues/599))
- `sort_indep_by` now errors on a key it cannot honor instead of
  silently returning unsorted output. Previously any unrecognized value
  — including a simple typo such as `".coutn"` — was quietly ignored,
  and any `.count`-prefixed value was treated as `.count`. Removed the
  `.count_total_indep` key, which was whitelisted but never computed and
  so could only ever error
  ([\#600](https://github.com/NIFU-NO/saros/issues/600))
- Corrected the documented basis for a character-vector `sort_dep_by`: a
  single label sorts by `.count`, while several labels sort by summed
  proportions (or counts when `data_label = "count"`). The 1.6.3
  documentation described both as count-based
  ([\#493](https://github.com/NIFU-NO/saros/issues/493))
- `cat_plot_html` now groups hover highlighting by category: hovering
  any bar highlights that category across every dependent variable, and
  hovering a legend key highlights its bars. Previously `data_id` was a
  per-row sequence, so hovering a bar highlighted only that bar and
  hovering a legend key highlighted nothing, because the legend’s
  `data_id` (the category) never matched the bars’ (a row number).
  Tooltips remain per bar
  ([\#458](https://github.com/NIFU-NO/saros/issues/458))
- Documented the `.range`, `.count`, `.proportion`, `.mean`, `.median`
  and `.sum_value` keys for `sort_dep_by`, and the `.factor_order`,
  `.variable_label`, `.count`, `.count_per_indep_group`, `.mean`,
  `.median` and `.sum_value` keys for `sort_indep_by`, none of which
  were listed in
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
  Corrected the documented default of `descend`, which is `TRUE` rather
  than `FALSE` ([\#493](https://github.com/NIFU-NO/saros/issues/493))
- `ggiraph` is now required at `>= 0.9.2`, the version that fixed the
  upstream “Failed setting attribute ‘data-id’/‘onclick’, mismatched
  lengths of ids and values” warnings when plot data contain `NA`
  ([\#457](https://github.com/NIFU-NO/saros/issues/457))
- [`get_dep_label_prefix()`](https://nifu-no.github.io/saros/dev/reference/get_dep_label_prefix.md)
  now returns `""` when the `dep_label_prefix` attribute is
  `NA_character_` or has more than one element, as its documentation
  promises. Previously it returned `NA` in that case, because
  `nzchar(NA)` is `TRUE`
  ([\#585](https://github.com/NIFU-NO/saros/issues/585))

### Deprecations

- `makeme(hide_for_crowd_if_all_na = )` is deprecated. `FALSE` never
  took effect: a variable that is all `NA` for a crowd has nothing to
  show, and it was dropped regardless – once by `keep_cols()`, which
  required at least one non-empty category whatever the argument said,
  and again by the per-crowd processing, which drops every all-`NA`
  dependent variable with a warning. Passing the argument, or setting it
  to `FALSE` through
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
  now warns that it is deprecated and has no effect. Output is
  unchanged. It will be removed in a future version
  ([\#626](https://github.com/NIFU-NO/saros/issues/626))

### Documentation

- New article on the website, “Reporting on one group: crowds and mesos
  reports”. It covers `crowd`, `mesos_var` and `mesos_group` in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  setting the group once with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
  naming the crowds, showing them as tabs with
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  and
  [`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md),
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md),
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md),
  the `hide_for_crowd_if_*` rules and what
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  returns when a crowd has nothing left to show. Its code is run when
  the site is built, so an example that stops working fails the build.
  It is an article and not a vignette, so it is not part of the
  installed package
  ([\#334](https://github.com/NIFU-NO/saros/issues/334))
- The five vignettes now have a `title` in their YAML header. Without
  one, the website listed each of them as “UNKNOWN TITLE” in the
  Articles menu and on the article index, and their pages had an empty
  heading ([\#334](https://github.com/NIFU-NO/saros/issues/334))
- Corrected the documented default of `save` in
  [`?crowd_plots_as_tabset`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md),
  which is `FALSE` and has been since the function was added. The
  example for it now shows `save = TRUE`
- Corrected the documented default of `crowd` in
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  which is `"all"` rather than `c("target", "others", "all")`, and the
  argument names in the `hide_for_all_crowds_if_hidden_for_crowd`
  example, which referred to `hide_variable_if_all_na` and
  `hide_for_all_if_hidden_for_crowd` – neither of which exists
  ([\#622](https://github.com/NIFU-NO/saros/issues/622))
- Corrected ten more documented defaults in
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  so that each is the default of the function: `data_label`
  (`"percentage_bare"`, not `"proportion"`),
  `hide_axis_text_if_single_variable` (`TRUE`), `label_separator`
  (`" - "`, not `NULL`), `colour_na` (`"grey"`, not `NULL`),
  `table_wide` (`TRUE`), `plot_height` (`15`, not `12`),
  `x_axis_label_width` and `strip_width` (`25`, not `20`), and
  `main_font_size` and `label_font_size` (`9`, not `6`). The four font
  sizes shared one description with one default, so `strip_font_size`
  and `legend_font_size`, which are `6`, now have a description of their
  own. The defaults themselves are unchanged. A test now compares every
  default that
  [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  states with the function, so the two cannot drift apart again
  unnoticed ([\#648](https://github.com/NIFU-NO/saros/issues/648))
- `devtools::document()` no longer rewrites files no source change had
  touched. A title line left stranded above
  [`validate_sort_indep_by()`](https://nifu-no.github.io/saros/dev/reference/validate_sort_indep_by.md)
  when it was added in
  [\#600](https://github.com/NIFU-NO/saros/issues/600) meant
  [`validate_sort_column()`](https://nifu-no.github.io/saros/dev/reference/validate_sort_column.md)’s
  block had no title of its own, so roxygen promoted its description
  into a four-line `\title{}`. Reattaching the line restores the title,
  and the two `.Rd` files that had simply never been resynced –
  `man/validate_sort_indep_by.Rd`, never generated, and
  `man/summarize_cat_cat_data.Rd`, still carrying the `sort_dep_by`
  wording [\#601](https://github.com/NIFU-NO/saros/issues/601) replaced
  – are now in step with their sources
  ([\#606](https://github.com/NIFU-NO/saros/issues/606))
- `_pkgdown.yml` now has an `articles:` section, grouping the vignettes
  into “Using saros” and “Background” so they appear in the site
  navigation. The group description cross-links to saros.base, which
  covers project setup, drafting the report structure and rendering
  ([\#334](https://github.com/NIFU-NO/saros/issues/334))
- New
  [`vignette("sorting")`](https://nifu-no.github.io/saros/dev/articles/sorting.md)
  documents every supported `sort_dep_by` and `sort_indep_by` key
  grouped by family, the precedence of ordered factors, the
  `descend`/`descend_indep` defaults, the validation errors, and setting
  a sort order once via
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  ([\#493](https://github.com/NIFU-NO/saros/issues/493))

### Internal Improvements

- Removed files that did not belong in the package repository: an
  AI-assistant workflow note (`.copilot-instructions.md`), a dated
  analysis of the sorting code (`copilot-analysis-sorting-problems.md`),
  a generated coverage report (`coverage_report.html`) and the HTML
  widget libraries it pulled in (`lib/`), together with their
  `.Rbuildignore` and `.gitignore` entries. The bare `lib` pattern in
  `.Rbuildignore` would also have kept any future file whose path
  contains those three letters out of the built package
- Documented, at all four call sites and with tests, that `crosstable()`
  computes `.mean` and `.median` over the *factor level codes* of
  ordinal scales rather than over the category labels. This is
  deliberate – saros summarizes ordinal survey scales whose categories
  are text – and had previously been mistaken for a bug
  ([\#577](https://github.com/NIFU-NO/saros/issues/577))

## saros 1.6.2

CRAN release: 2026-04-29

### Breaking Changes

- **Removed deprecated `embed_*` functions**: `embed_cat_prop_plot()`,
  `embed_cat_table()`, and `embed_chr_table_html()` have been removed.
  These were soft-deprecated since v1.1.0. Use
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  instead (e.g., `makeme(type = "cat_prop_plot_html")`,
  `makeme(type = "cat_table_html")`, `makeme(type = "chr_table_html")`).
- **`cat_plot_docx` now uses girafe global settings for colors**: The
  `colour_palette` parameter has been removed from `cat_plot_docx`.
  Instead, colors are now controlled exclusively through
  `global_settings_set(fn_name = "girafe")` for consistency with HTML
  plots. This enables unified color management across all output formats
  (HTML and DOCX). Checkbox plot support (`checked`, `not_checked`,
  `colour_2nd_binary_cat`) is now also available for DOCX plots, with
  automatic legend hiding and label suppression for the unchecked
  category. Users should migrate from
  `makeme(..., colour_palette = c(...))` to
  `global_settings_set(fn_name = "girafe", new = list(palette_codes = list(c(...))))`.

### New Features

- New `sort_dep_by = ".range"` orders dependent variables by the spread
  (max - min) of their category proportions, i.e. by how unevenly the
  answers are distributed. Variables where one category dominates sort
  first with the default `descend = TRUE`
  ([\#494](https://github.com/NIFU-NO/saros/issues/494))
- New `sort_indep_by = ".count_per_indep_group"` orders the categories
  of the independent variable by the total number of valid responses in
  each group, so groups can be ordered by size rather than by response
  pattern ([\#492](https://github.com/NIFU-NO/saros/issues/492))
- [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  and
  [`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md)
  now insert Quarto `{{< pagebreak >}}` shortcodes between items when
  rendering to paginated formats (docx, typst, PDF). HTML-based formats
  (including revealjs and slidy) are detected via
  [`knitr::is_html_output()`](https://rdrr.io/pkg/knitr/man/output_type.html)
  and are never page-broken. A new `pagebreak` parameter (`"auto"`,
  `"always"`, `"never"`) controls this behaviour
- Added
  [`check_quarto_website_index()`](https://nifu-no.github.io/saros/dev/reference/check_quarto_website_index.md)
  function to detect folders in a Quarto website project that contain
  `.qmd` files but are missing an `index.qmd`. Missing index files often
  cause broken navigation menus. Issues a `cli` warning listing the
  offending folders.
- Added
  [`quarto_pdf_post_render()`](https://nifu-no.github.io/saros/dev/reference/quarto_pdf_post_render.md)
  function for use as a Quarto post-render script. For each rendered
  PDF, it checks for a matching DOCX file, extracts the document title
  from the DOCX metadata, sets it as the PDF metadata title (via
  Ghostscript), and updates the link text in the corresponding
  `index.html`. Defaults to reading output files from the
  `QUARTO_PROJECT_OUTPUT_FILES` environment variable set by Quarto
  during project render.
- Added
  [`make_file_links()`](https://nifu-no.github.io/saros/dev/reference/make_file_links.md)
  function for dynamically creating markdown lists with links to files.
  Extracts document titles from DOCX, PPTX, and PDF file metadata and
  generates formatted markdown lists. Ideal for creating navigation
  links in Quarto/RMarkdown documents that point to generated reports in
  a folder. Supports glob patterns, recursive search, and customizable
  list formatting (unordered or numbered). It appends a file extension
  suffix to link labels when multiple file types are present for the
  same base name, making it clear which format each link points to.
- Enhanced
  [`ggsaver()`](https://nifu-no.github.io/saros/dev/reference/ggsaver.md)
  to automatically apply colour palettes from
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  global settings when saving plots. This ensures saved PNG/PDF images
  match the appearance of interactive plots displayed with
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md).
  Palette settings can be configured via
  `global_settings_set(fn_name = "girafe", new = list(palette_codes = ...))`
  and will be automatically applied when saving plots through
  [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  or direct
  [`ggsaver()`](https://nifu-no.github.io/saros/dev/reference/ggsaver.md)
  calls
- Added `folder` and `file_prefix` parameters to
  [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  for controlling where files are saved and what prefix to use for
  filenames
- Enhanced
  [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  to support global settings inheritance via
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
  consistent with other saros functions like
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  and
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
- **Unified DOCX plot types**: Merged `cat_prop_plot_docx` and
  `cat_freq_plot_docx` into a single `cat_plot_docx` type, bringing it
  in line with the `cat_plot_html` API. The `freq` parameter now
  controls whether to create stacked proportion/percentage plots
  (`freq=FALSE`, default) or dodged frequency plots (`freq=TRUE`)
- **Added DOCX table types**: New `cat_table_docx` and `chr_table_docx`
  output types for creating Word document tables. These types use
  [`officer::body_add_table()`](https://davidgohel.github.io/officer/reference/body_add_table.html)
  to embed tables in Word documents. Like HTML table types, they return
  data.frames when `docx_return_object=TRUE`, enabling flexible table
  composition
- Added `docx_return_object` parameter to
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  to control return type for DOCX outputs. When `TRUE`, returns the
  underlying object (mschart for plots, data.frame for tables) instead
  of embedding it in an rdocx document, enabling more flexible
  composition of Word documents
- **Refactored
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  to S3 generic**: Now supports both `ggplot2` objects (from
  `type="cat_plot_html"`) and `mschart` objects (from
  `type="cat_plot_docx", docx_return_object=TRUE`). This enables
  automatic height calculation for Word charts, making it easier to size
  charts consistently across output formats
- **Refactored
  [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  to S3 generic**: Now supports both `ggplot2` objects and `mschart`
  objects, similar to
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md).
  This enables consistent sample size reporting across both HTML and
  Word chart outputs, making it easier to annotate charts with N ranges
  regardless of output format

### Bug Fixes

- Updated
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  tests to use dynamic
  [`rlang::hash()`](https://rlang.r-lib.org/reference/hash.html) values
  instead of hardcoded hashes, preventing fragile failures when hash
  representations change across environments or versions
  ([\#587](https://github.com/NIFU-NO/saros/issues/587))
- [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  now gives an informative error when passed table output (e.g. from
  `type = "cat_table_html"`) instead of plot output, directing users to
  [`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md)
  ([\#515](https://github.com/NIFU-NO/saros/issues/515))
- [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  now gives an informative error when passed table output instead of
  plot output, instead of failing with a cryptic `.category_order`
  column-not-found error
  ([\#515](https://github.com/NIFU-NO/saros/issues/515))
- Fixed
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  to return a static `ggplot` object instead of a `girafe` object when
  rendering in non-HTML knitr documents (e.g. PDF, Word). Previously the
  interactive widget was returned unconditionally, causing rendering
  failures in non-HTML output formats
  ([\#551](https://github.com/NIFU-NO/saros/issues/551))
- Fixed `cat_plot_html` data labels being left-aligned instead of
  centered. The `hjust` value for `geom_label` was corrected from 0 to
  0.5 ([\#553](https://github.com/NIFU-NO/saros/issues/553))
- Fixed
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  for checkbox variables to compare on the `checked` category (or the
  first non-NA category as fallback) rather than always using the first
  category. This ensures the correct proportion is highlighted when the
  variable uses `checked`/`not_checked` encoding
  ([\#556](https://github.com/NIFU-NO/saros/issues/556))
- Fixed
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  color legend inconsistency across mesos groups. Category color
  assignment now only computes full factor levels for factor/ordered
  variables, preventing spurious extra colors from appearing in legends
  for non-factor variables
  ([\#552](https://github.com/NIFU-NO/saros/issues/552),
  [\#555](https://github.com/NIFU-NO/saros/issues/555))
- Fixed
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  showing zero proportions due to `.variable_label_original` being
  overwritten by the N-suffix mutation in `add_n_to_label()` before it
  could be used for joining. The original column is now preserved before
  any label mutation
  ([\#554](https://github.com/NIFU-NO/saros/issues/554))
- Fixed `int_plot_html` to always hide the fill legend (previously shown
  for single dep without indep), and to correctly respect
  `hide_axis_text_if_single_variable` (previously ignored for
  `int_plot_html`, only applied to `cat_plot_html`)
  ([\#557](https://github.com/NIFU-NO/saros/issues/557))
- Fixed `cat_plot_docx` percentage plots to show consistent axis breaks
  at 0%, 25%, 50%, 75%, and 100% by setting axis limits (0-1) and major
  unit (0.25; experimental) for the y-axis. This improves readability
  and consistency across Word document charts
- Fixed default font sizes for `cat_plot_docx`: increased
  `label_font_size` and `main_font_size` defaults from 6 to 9 for better
  readability in Word documents
- Fixed `hide_axis_text_if_single_variable` parameter not being
  respected in `cat_plot_docx` output. The function now properly hides
  axis labels for single-variable plots when this parameter is `TRUE`,
  matching the behavior of `cat_plot_html`
- Fixed `colour_palette` parameter not being applied in `cat_plot_docx`
  output. The mschart library requires colour palettes to be named
  vectors where names match category levels, and the length must match
  the number of categories. The function now: (1) names the colour
  palette vector with category levels, (2) expands the palette with
  generated colours if user provides fewer colours than categories,
  and (3) trims the palette if user provides more colours than needed
- Fixed
  [`set_pdf_metadata_title()`](https://nifu-no.github.io/saros/dev/reference/set_pdf_metadata_title.md)
  corrupting non-ASCII characters (e.g. æøå) in PDF metadata titles. The
  pdfmark title is now encoded as a UTF-16BE hex string with BOM instead
  of a plain PostScript literal, avoiding locale/codepage-dependent byte
  interpretation by Ghostscript
- Fixed
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  where `hide_axis_text_if_single_variable=TRUE` was paradoxically
  giving larger heights than `FALSE`. Now correctly detects when axis
  text has been hidden (via `.variable_label_original` column) and
  applies a reduction factor (default 0.6 via
  `multiplier_hide_axis_single_var` parameter) plus reduced minimum
  height, resulting in appropriately smaller plots when axis text is
  hidden
- Fixed
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  for `int_plot_html` plots: previously always returned `max` (12)
  regardless of plot complexity, and errored with “only supports a
  single indep variable” when an indep variable was present (because
  `.value` was falsely detected as a second indep column). Height now
  scales properly with `n_y` and `n_cats_x` via
  [`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md)
  with `n_cats_y = 1` and `n_legend_lines = 0`
- Fixed
  [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  for `int_plot_html` plots to report N range per dependent variable
  instead of total count across all variables. Now correctly calculates
  sample size separately for each variable and reports the range (e.g.,
  \[250-299\] when variables have different amounts of missing data)
- Fixed `guess_legend_ncols()` in
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  to properly handle fill aesthetics using expressions like
  `fill = factor(cyl)`. The function now uses
  [`get_fill_levels()`](https://nifu-no.github.io/saros/dev/reference/get_fill_levels.md)
  to evaluate expressions in data context instead of direct column
  access, preventing “no non-missing arguments to max; returning -Inf”
  warnings
- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  now gives an informative error message when the requested output type
  is incompatible with the dependent variable types (e.g., using
  `type = "cat_table_html"` with numeric variables, or
  `type = "int_plot_html"` with factor variables). Previously this
  produced a cryptic error about setting an attribute on NULL.

### Internal Improvements

- **Optimized
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  ggplot height estimation**: The function now extracts information
  directly from the ggplot object for more accurate height calculations:
  - Reads the actual font size from the ggplot theme (`base_size`)
    instead of using a fixed default, so heights scale correctly when
    users change the global ggplot2 theme (e.g.,
    `theme_gray(base_size = 14)`)
  - Detects legend position from the theme — when the legend is at the
    sides (`"right"`, `"left"`) or hidden (`"none"`), no vertical space
    is allocated for it, producing more compact figures
  - Simulates actual text wrapping (via
    [`count_max_wrapped_lines()`](https://nifu-no.github.io/saros/dev/reference/count_max_wrapped_lines.md))
    to count the true number of lines labels wrap to, instead of
    estimating from character counts
- Fixed
  [`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md)
  strip angle condition to use `abs(strip_angle)`, so negative angles
  (e.g., -90° from default ggplot2 strip themes) are handled identically
  to their positive counterparts
- Extracted shared color resolution logic into
  [`resolve_category_colors()`](https://nifu-no.github.io/saros/dev/reference/resolve_category_colors.md)
  helper, removing duplication across `make_content.cat_plot_html()`,
  `make_content.cat_plot_docx()`, and related functions
  ([\#548](https://github.com/NIFU-NO/saros/issues/548))
- **Major refactoring of validation infrastructure** (implements
  refactoring opportunities
  [\#1](https://github.com/NIFU-NO/saros/issues/1) and
  [\#4](https://github.com/NIFU-NO/saros/issues/4)):
  - All validation functions now use consistent `validate_*` prefix for
    better discoverability via auto-complete (e.g.,
    [`validate_bool()`](https://nifu-no.github.io/saros/dev/reference/validate_bool.md),
    [`validate_integerish()`](https://nifu-no.github.io/saros/dev/reference/validate_integerish.md),
    [`validate_double()`](https://nifu-no.github.io/saros/dev/reference/validate_double.md),
    [`validate_string()`](https://nifu-no.github.io/saros/dev/reference/validate_string.md))
  - Added
    [`validate_params()`](https://nifu-no.github.io/saros/dev/reference/validate_params.md)
    helper function that consolidates multiple parameter validations
    into a single declarative call, reducing code duplication from 30+
    lines to ~5 lines in
    [`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md)
  - Created validation rule builders
    ([`validate_integerish_rule()`](https://nifu-no.github.io/saros/dev/reference/validate_integerish_rule.md),
    [`validate_double_rule()`](https://nifu-no.github.io/saros/dev/reference/validate_double_rule.md),
    [`validate_bool_rule()`](https://nifu-no.github.io/saros/dev/reference/validate_bool_rule.md),
    [`validate_string_rule()`](https://nifu-no.github.io/saros/dev/reference/validate_string_rule.md))
    for more expressive and maintainable validation specifications in
    `validate_makeme_options()`
  - Maintained backwards compatibility with `check_*` aliases for
    existing code
  - Improved code maintainability and readability across
    validation-heavy functions
- Added
  [`is_int_plot_html()`](https://nifu-no.github.io/saros/dev/reference/is_int_plot_html.md)
  helper function to centralize detection logic for int_plot_html data
  structures, improving code maintainability and consistency across
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  and `n_rng2()`

## saros 1.6.1

CRAN release: 2026-01-28

### New Features

- Added `quiet` parameter to
  [`global_settings_reset()`](https://nifu-no.github.io/saros/dev/reference/global_settings_reset.md)
  to optionally suppress informational messages when resetting global
  settings to package defaults
- **Addressed issue
  [\#510](https://github.com/NIFU-NO/saros/issues/510)**:
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  now defaults to `type = "auto"` which intelligently detects the
  appropriate output type based on dependent variable classes:
  - Numeric variables -\> `int_plot_html`
  - Single character variable -\> `chr_table_html`
  - Factor/ordered or multiple character variables -\> `cat_plot_html`
  - Unsupported types (Date, POSIXct, POSIXt, list, complex) produce
    clear error messages identifying the problematic variables
  - This eliminates the uninformative “arguments must have same length”
    error when accidentally providing numeric variables without
    specifying type. Mixed variable types produce a clear error message
    suggesting the correct type to use

### Bug Fixes

- Fixed issue [\#518](https://github.com/NIFU-NO/saros/issues/518) where
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  with `save = NULL` produced cryptic “object ‘caption’ not found”
  error. Added proper validation to ensure `save` parameter is a single
  logical value (TRUE or FALSE)
- Fixed
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  where second group (others) proportions incorrectly became zero.
  Refactored to process each variable separately, ensuring both groups’
  proportions are correctly calculated per variable
- Fixed
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  where `n_highest_categories=2` with binary (2-category) variables
  summed all categories to 1.0, producing uninformative results. Now
  only applies `n_highest_categories` when the variable has more
  categories than the threshold, otherwise uses only the single
  highest/lowest category
- Fixed issue [\#511](https://github.com/NIFU-NO/saros/issues/511) where
  `x_axis_label_width` parameter had no effect in `int_plot_html` when
  no independent variable was present. The
  [`apply_label_wrapping()`](https://nifu-no.github.io/saros/dev/reference/apply_label_wrapping.md)
  function now correctly wraps `.variable_label` when
  `indep_length == 0`
- Fixed issue [\#512](https://github.com/NIFU-NO/saros/issues/512) where
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  with multiple crowds produced identical plots instead of
  crowd-specific filtered data. The
  [`process_crowd_data()`](https://nifu-no.github.io/saros/dev/reference/process_crowd_data.md)
  function now correctly passes filtered `subset_data` to
  [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  for each crowd, ensuring each plot displays statistics computed from
  only that crowd’s data subset
- Fixed
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  to handle cases where `.category_order` contains NA values by using
  `na.rm = TRUE` when calculating max values, preventing “NA/NaN
  argument” errors
- Fixed `n_rng2()` to correctly calculate sample sizes for
  `int_plot_html` plots by only checking complete cases on relevant
  variables (`.value` and independent variables) instead of all columns
  in the dataset. Also modified `make_content.int_plot_html()` to only
  include necessary columns in the plot object, reducing memory
  footprint

## saros 1.6.0

CRAN release: 2025-11-10

### Breaking Changes

- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  returns an empty data.frame instead of `NULL` when no plot or table
  can be created, simplifying downstream code (e.g. `gt::gt()` fails if
  served `NULL`)
- Resolved issue [\#372](https://github.com/NIFU-NO/saros/issues/372) -
  `descend` parameter now works correctly with ordered factors while
  preserving their inherent level ordering. Ordered factors maintain
  their natural order as the base, but `descend` can reverse the display
  order
- Enhanced `custom_palette()` to allow `priority_palette_codes` to
  supplement base palette when insufficient colors are available
- Improved color palette handling for explicit NA factor levels when
  using `showNA = "always"`

### New Features

#### New Functions and Output Types

- **New output type:** `makeme(type = "int_plot_html")` for interactive
  interval plots with violin and box plots
- **New function**:
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  to generate textual summaries from two categorical mesos-scale plots,
  highlighting significant differences in selected categories between
  groups. Supports global settings via
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
  (closes [\#506](https://github.com/NIFU-NO/saros/issues/506))
- **New function**:
  [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  to convert a list of ggplot2 objects (typically from
  `makeme(crowd = ...)`) into Quarto tabsets with automatic height
  calculation and optional download links. Supports both categorical and
  interval plots with intelligent auto-detection based on plot layers
- **New exported function**:
  [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  generates figure title suffixes with N range and optional download
  links for plots

#### Enhanced Functionality

- Added support for `data_label = "mean"` and `data_label = "median"` in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  for `type = "cat_*_html"` outputs (addresses issue
  [\#460](https://github.com/NIFU-NO/saros/issues/460))
- Added `data_label_position` argument to
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  allowing data labels to be positioned at “center”, “bottom”, “top”, or
  “above” bars in categorical plots (addresses issue
  [\#365](https://github.com/NIFU-NO/saros/issues/365))
- Enhanced `chr_table_html` to support multiple independent variables
  for displaying background context with open-ended text responses
- Added `na_colour` parameter to
  [`hex_bw()`](https://nifu-no.github.io/saros/dev/reference/hex_bw.md)
  function to allow customization of text color for NA fills (default:
  “#ffffff”)
- Added `colour_2nd_binary_cat` parameter to
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  for checkbox plots - when set with `checked`/`not_checked`, reverses
  category order so the second category receives the specified color

### Sorting Improvements

- Independent-variable ordering is now computed per dependent variable,
  allowing indep order to vary per dep; `descend_indep` now consistently
  reverses indep order across tables and plots; plots use centralized
  `.indep_order` when indep is on the x-axis; ordered indep factors take
  precedence over `sort_indep_by` (reversed only when
  `descend_indep=TRUE`); legends preserve unused response levels in
  `.category`
- Implemented B1 strategy for direct column-based sorting via
  whitelists. Allowed keys for dependent variables are now centrally
  defined and enforced; independent variables use a similar whitelist
  (including `.count_total_indep`). This prevents accidental sorting on
  arbitrary or missing columns and clarifies supported behavior
- `sort_indep_by` now explicitly defaults to `".factor_order"` and
  accepts `NULL` (treated as `".factor_order"`). When no independent
  variable is provided (`indep = NULL`), specifying `sort_indep_by` or
  `descend_indep` no longer errors; they are simply ignored
- Improved sorting stability for dependent variables with
  missing/duplicate labels — internal joins for computing `.dep_order`
  now key by `.variable_name` (unique) instead of `.variable_label`,
  preventing many-to-one join errors in edge cases while preserving
  displayed labels

### Bug Fixes & Improvements

#### Critical Fixes

- **CRITICAL:** Resolved bug in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  where combinations of valid factor variables with all-NA factor
  variables incorrectly threw “mix of categorical and continuous
  variables” error. Variable type checking now uses filtered variable
  lists instead of original lists, preventing premature type validation
  errors
- Resolved issue [\#464](https://github.com/NIFU-NO/saros/issues/464) -
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  failures for sigtest_table when dep and indep variables overlap. Now
  automatically excludes indep variables from dep selection to prevent
  conflicts

#### Robustness Improvements

- Added vector length validation in
  [`get_fig_title_suffix_from_ggplot()`](https://nifu-no.github.io/saros/dev/reference/get_fig_title_suffix_from_ggplot.md)
  to prevent subscript-out-of-bounds errors when vectorized parameters
  have mismatched lengths
- `n_rng2()` now gracefully handles plots not created by
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  by calculating N from complete cases instead of aborting, and properly
  handles all-NA and empty `.count_per_indep_group` values by returning
  “0” with clear warnings instead of producing infinite values
- [`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
  now validates each plot individually in the loop, preventing invalid
  objects from causing failures
- Improved empty data frame handling throughout - using
  [`is.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) and
  [`nrow()`](https://rdrr.io/r/base/nrow.html) checks instead of
  [`length()`](https://rdrr.io/r/base/length.html) for more reliable
  validation

#### Other Fixes

- Resolved faceting issue in `int_plot_html` where
  `label_separator = NULL` with independent variables caused
  violin/boxplot and label geoms to appear in separate facets due to
  inconsistent string wrapping
- Removed unnecessary “multiple main questions” warning when using
  `label_separator = NULL`, as having different main questions is
  expected behavior
- Corrected double NA check logic in `check_bool()` function - removed
  redundant condition that made validation always pass for NA values
- Improved NULL and NA handling in `glue_together_range()` to prevent
  edge case failures with empty or invalid data ranges
- Improved robustness of `check_no_duplicated_label_suffix()` to handle
  empty data frames and missing columns gracefully
- Enhanced `check_sort_by()` validation to properly handle empty
  character vectors with clear error messages
- Improved `keep_subitem()` to handle character inputs and use factor
  levels for better NA handling
- Simplified
  [`arrange_table_data()`](https://nifu-no.github.io/saros/dev/reference/arrange_table_data.md)
  sorting logic for better reliability
- Updated documentation reference from
  [`ggplot2::theme_set()`](https://ggplot2.tidyverse.org/reference/get_theme.html)
  to
  [`ggplot2::set_theme()`](https://ggplot2.tidyverse.org/reference/get_theme.html)
  due to ggplot2 4.0.0
- Fixed `custom_palette()` in
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  to properly handle unnamed elements in `priority_palette_codes` as
  colors for “NA” category. Previously, unnamed elements were filtered
  out, causing NA categories to receive no color assignment (appearing
  as white fill with white text)

### Performance Enhancements

- Optimized
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  examples for 73.8% faster execution (6.6s → 1.7s total). Reduced
  variable counts and crowd configurations while maintaining educational
  value
- Updated
  [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  example for consistency with optimized examples
- Completely rewrote the `.spread` algorithm in
  [`subset_vector()`](https://nifu-no.github.io/saros/dev/reference/subset_vector.md)
  for better spread maximization using evenly spaced positions

### Internal Refactoring

- Substantially modularized internal implementation of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  into focused helper functions (argument setup, crowd processing,
  output assembly, validation). Improves readability, testability, and
  robustness without changing public API (closes
  [\#368](https://github.com/NIFU-NO/saros/issues/368))
- Split `post_process_makeme_data()` into focused single-responsibility
  functions:
  [`process_indep_factor_levels()`](https://nifu-no.github.io/saros/dev/reference/process_indep_factor_levels.md)
  for general factor reversal and `process_binary_category_colors()` for
  cat_plot_html-specific binary category processing
- Moved `process_binary_category_colors()` logic from
  `make_content.cat_plot_html()` to
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md),
  consolidating all color-related logic in one place
- Refactored checkbox plot handling in
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  to integrate `colour_2nd_binary_cat` parameter with
  `convert_to_checkbox_plot()` function
- Modularized tabular I/O functionality - renamed `pretty_tabular.R` to
  `tabular_write.R` and extracted `tabular_read()` function into
  separate file
- Centralized global constants (sorting whitelists) in `zzz.R` under
  `.saros.env` for easier maintenance
- Extracted duplicate label wrapping logic into
  [`apply_label_wrapping()`](https://nifu-no.github.io/saros/dev/reference/apply_label_wrapping.md)
  helper function, improving maintainability and consistency
- Added explicit return statement in `make_content.int_plot_html()` for
  clarity
- Added `.onUnload()` function to clean up global options when package
  is unloaded, preventing option pollution in user’s R session
- Using `air` for consistent code formatting
- **CRAN Compliance:** Reduced string lengths in documentation for
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  and
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  functions to meet CRAN’s character limit per line requirement

### Development & Testing

- Added comprehensive test coverage for
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  helper functions with full roxygen2 documentation and
  [@keywords](https://github.com/keywords) internal annotation for
  internal API clarity
- Added comprehensive visual regression testing for `int_plot_html`
  using vdiffr snapshot tests covering various scenarios
- Added comprehensive test coverage for utility validation functions and
  edge cases including all-NA variables
- Added test coverage for global settings support in
  [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
  with proper cleanup using
  [`withr::defer()`](https://withr.r-lib.org/reference/defer.html)
- Added VS Code configuration for improved development experience
- Added `survey` package to Suggests for enhanced testing capabilities
- Updated build ignore patterns for coverage reports and library files

## saros 1.5.4

CRAN release: 2025-06-04

- Fix: Corrected error introduced in 1.5.3

## saros 1.5.3

CRAN release: 2025-06-02

- Fix: `makeme` now handles arguments in parent frame scopes correctly.
- Fix: internal function `get_common_levels` now works with no provided
  `col_pos`.

## saros 1.5.1

CRAN release: 2025-02-12

- Feature: Added `".percentage"` as valid (sorting) column
- Feature: `cat_table_html` returns NULL if nothing to display
- Fix: `scale_x_reordered` now only sorts when needed
- Fix: `cat_table_html` takes showNA properly
- Minor: refactoring of `cat_plot_html`

## saros 1.5.0

CRAN release: 2025-01-10

### Major changes

- Lots of settings for
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  useful for creating plots comparing a group with all other groups
  combined, or everyone.
- [`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md)
  finally works adequately for 90 percent of figure combinations.
- Global settings inheritance for
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md),
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md),
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md),
  [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
- New function `makeme(type="int_plot_html")` for violin plots

### Minor changes

- `makeme(type="cat_plot_html")` no longer shows a line one the y axis
  for single variable plots.
- Refactored `crosstable.data.frame()` and `crosstable.survey()`
  methods.
- Many more tests.
- Countless bugfixes.

## saros 1.2.0

CRAN release: 2024-09-03

### Major changes

- `embed_*`-functions are replaced by `makeme(type="cat_plot")` etc
  - [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
    takes S3-methods which eases expansions.
  - `embed_*` are thus lifecycle soft-deprecated.

### New features

- [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  gives the n_range for a given dataset, dependent and independent
  variables.
- [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  same as
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  but takes a
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)-object
  for convenience.
- [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  for generating downloadable figures, tables, data or anything else, on
  the spot.
- [`ggsaver()`](https://nifu-no.github.io/saros/dev/reference/ggsaver.md)
  is a minor wrapper to ease using make_link with ggplot2::ggsave().
- [`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md)
  estimates the optimal figure height for a horizontal barchart.
- [`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
  same as above, but takes a makeme()-object for convenience.
- `makeme(type="cat_plot_html")` allows sorting within each dependent
  variable-by-independent variable (facet-sort)

### Bugfixes

- Too many to list, but see saros 1.1.0 for some of them.

## saros 1.1.0

-feat: Removed colour_palette
([\#328](https://github.com/NIFU-NO/saros/issues/328)) -fix: Argument
`chapter_qmd_start_section_filepath` now has effect.
([\#321](https://github.com/NIFU-NO/saros/issues/321)) -fix: simplified
`create_email_credentials()`
([\#305](https://github.com/NIFU-NO/saros/issues/305)) -fix: pkgdown for
recode_checkbox_sets
([\#304](https://github.com/NIFU-NO/saros/issues/304)) -fix:
cat\_\*\_plot now displays keys for unused categories in legend
([\#301](https://github.com/NIFU-NO/saros/issues/301)) -fix:
`single_y_bivariates_if_deps_above()` no longer affects univariates
([\#300](https://github.com/NIFU-NO/saros/issues/300)) -fix: More robust
estimate_plot_height if dep only has one NA category
([\#299](https://github.com/NIFU-NO/saros/issues/299)) -fix:
Significance test now works in edge cases
([\#297](https://github.com/NIFU-NO/saros/issues/297)) -feat: chr_table
now ignores NA and empty strings.
([\#296](https://github.com/NIFU-NO/saros/issues/296)) -fix:
`serialized_format` now actually supports `{qs}`, if installed.
([\#293](https://github.com/NIFU-NO/saros/issues/293)) -feat: Added
default to replace_heading_for_group
([\#291](https://github.com/NIFU-NO/saros/issues/291)) -feat: Removed
flexi-app ([\#289](https://github.com/NIFU-NO/saros/issues/289)) -feat:
Removed unnecessary rendering-assistance tools.
([\#287](https://github.com/NIFU-NO/saros/issues/287)) -feat:
`gen_qmd_index` has now been refactored
([\#286](https://github.com/NIFU-NO/saros/issues/286)) - simplified to
`gen_qmd_file`, which better handles index and report - Also allows
separate qmd_snippets at start and end for index and - Extract formats
from report_header_yaml which is used to create links -fix:
insert_obj_in_qmd now uses conv_to_valid_obj_name() again
([\#284](https://github.com/NIFU-NO/saros/issues/284)) -feat: Removed
saving png files as it is rarely used.
([\#283](https://github.com/NIFU-NO/saros/issues/283)) -fix:
`crosstable3()` now handles character vectors.
([\#278](https://github.com/NIFU-NO/saros/issues/278))

## saros 1.0.5

## saros 1.0.3

- Added more arguments for plot text sizes, with more useful defaults
  for Word and HTML layouts.
- `attach_qualtrics_labels` is now more flexible.
- Minor fix in `sanitize_labels`.
- Internal change to accommodate ggplot2 3.5.0.
- Improved performance for argument validation checks.
- `setup_access_restrictions` now accepts NULL password input.
- `setup_access_restrictions` now can warn instead of error if
  `rel_parent_path` does not exist.
- `sort_by` now correctly sorts with `descend=TRUE` for “.upper”, etc.
- Fixed `list_available_element_types`
- Set one long-running test for `draft_report` to only run on
  maintainer’s local computer.
- `sanitize_labels` now has option to translate ASCII HTML-escaped
  characters to unicode.

## saros 1.0.1

CRAN release: 2024-01-26

- Minor fixes for CRAN manual review

## saros 1.0.0

- Submitted to CRAN

## saros 0.9.1

- First version ready
