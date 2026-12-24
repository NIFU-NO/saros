# Comparing groups, questions and survey cycles

``` r

library(saros)

# Plots from makeme() take their look from the ggplot2 theme of the session
ggplot2::theme_set(
  ggplot2::theme_classic() +
    ggplot2::theme(
      legend.position = "bottom",
      title = ggplot2::element_blank()
    )
)
```

## Scope

This article covers what saros 2.x adds to
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
for comparing results within one figure or table:

- columns of numbers beside the bars, such as the mean of everyone,
- a crowd for the rest of the unit above a group,
- keeping the questions with the highest or lowest results, or those
  where a group differs most from a reference,
- putting the current survey cycle next to the previous one,
- one number for each theme, for the first page of a report,
- a note for the reader on what is not shown.

Everything here needs saros 2.0.0.9000 or later, the development version
on GitHub. The crowds, `mesos_var` and `mesos_group`, and the rules that
hide results for small groups, are explained in [Reporting on one group:
crowds and mesos
reports](https://nifu-no.github.io/saros/dev/articles/crowds.md). They
apply to everything below.

The examples use `survey`, a copy of `ex_survey` with two columns added:
the survey cycle each respondent answered in, and the region of their
university.

``` r

survey <- ex_survey
# Two survey cycles: every other respondent answered in 2023
survey$year <- rep(c(2025, 2023), length.out = nrow(survey))
# Universities A to C are in the north, D and E in the south
survey$region <- ifelse(
  survey$f_uni %in% c("Uni of A", "Uni of B", "Uni of C"),
  "North",
  "South"
)
```

As in the crowds article, Uni of A plays the group that the report is
written for:

``` r

global_settings_set(
  new = list(mesos_var = "f_uni", mesos_group = "Uni of A"),
  fn_name = "makeme",
  quiet = TRUE
)
```

## Numbers beside the bars

`side_columns` puts columns of numbers to the right of the bars of
`type = "cat_plot_html"`, on the same line as each bar. Here Uni of A is
shown with its own mean and the mean of everyone:

``` r

p <- makeme(
  data = survey,
  dep = p_1:p_4,
  showNA = "never",
  crowd = "target",
  side_columns = c("mean", "mean_all")
)
```

``` r

girafe(p)
```

The keywords are:

| Keyword | The column shows |
|----|----|
| `"mean"` | The mean of the crowd in the figure |
| `"mean_all"`, `"mean_target"`, `"mean_others"`, `"mean_parent"` | The mean of that crowd, which need not be in `crowd` |
| `"share_na"` | The share, in percent, of those who answered who chose one of `categories_treated_as_na`, such as “Don’t know” |
| `"change"`, `"change_pp"` | The change since the previous survey cycle; see [The previous survey cycle](#the-previous-survey-cycle) |

A few rules hold for all of them:

- A mean is of the valid answers, as level codes: 1 for the first
  category, 2 for the second and so on, without
  `categories_treated_as_na`. It has one decimal, and survey data are
  weighted.
- A crowd compared with follows the hide rules. A question hidden for it
  leaves its cell empty, so the column never shows what a rule keeps
  back.
- With `indep`, each group is compared with the same group of the other
  crowd.
- The bars must be horizontal, as they are by default.

The headings come from `translations`: `side_heading_mean`,
`side_heading_share_na` and `side_heading_mean_crowd`, where `%s` stands
for the name of the crowd.
[`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
adds room for them, as above. The values are also columns of the
figure’s data, `.side_mean`, `.side_mean_all` and so on, so a file saved
with `make_link(p$data)` has them:

``` r

unique(p$data[c(".variable_label", ".side_mean", ".side_mean_all")])
#>    .variable_label .side_mean .side_mean_all
#> 1        Red Party   2.575758       2.776667
#> 5      Green Party   2.606061       2.773333
#> 9     Yellow Party   2.878788       2.843333
#> 13      Blue Party   2.548387       2.593985
```

## The rest of the unit above

A study programme is often best compared with the other programmes of
its own institution, and an institution with the others of its region.
The crowd `"parent"` is that rest. `mesos_parent_var` names the column
that holds the parent of each group, and the parent of Uni of A is
looked up in the data, so the same chunk works for every group:

``` r

tbls <- makeme(
  data = survey,
  dep = p_1:p_4,
  type = "cat_table_html",
  showNA = "never",
  crowd = c("target", "parent", "all"),
  mesos_parent_var = "region"
)
tbls$Parent
#> # A tibble: 4 × 6
#>   To what extent do you agree or…¹ Strongly disagree (%…² Somewhat disagree (%…³
#>   <ord>                            <chr>                  <chr>                 
#> 1 Red Party                        16                     19                    
#> 2 Green Party                      20                     21                    
#> 3 Yellow Party                     19                     15                    
#> 4 Blue Party                       27                     16                    
#> # ℹ abbreviated names:
#> #   ¹​`To what extent do you agree or disagree to the following policies`,
#> #   ²​`Strongly disagree (%)`, ³​`Somewhat disagree (%)`
#> # ℹ 3 more variables: `Somewhat agree (%)` <chr>, `Strongly agree (%)` <chr>,
#> #   `Total (N)` <int>
```

These are the respondents at Uni of B and Uni of C, the rest of the
north. `parent_includes_target = TRUE` makes the parent the whole
region, Uni of A included. Name the tab with
`translations = list(crowd_parent = "...")`.

The parent follows the target as the others do: a question hidden for
the target is hidden for the parent, also when `crowd` does not ask for
the target. A group whose rows have more than one parent, or none, is an
error.
[`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
takes `crowd = "parent"` and `mesos_parent_var` too.

## The highest and lowest results

A battery of many questions can be too long for a figure, or for the
first page of a report. `dep_first_n` and `dep_last_n` keep the first or
last *n* questions in the order of `sort_dep_by`. With
`sort_dep_by = ".upper"`, the first are those with the largest share in
the upper categories:

``` r

makeme(
  data = survey,
  dep = a_1:a_9,
  type = "cat_table_html",
  showNA = "never",
  sort_dep_by = ".upper",
  dep_first_n = 3
)
#> # A tibble: 3 × 4
#>   `Do you consent to the following?` `No (%)` `Yes (%)` `Total (N)`
#>   <fct>                              <chr>    <chr>           <int>
#> 1 Agreement #4                       46       54                275
#> 2 Agreement #2                       48       52                264
#> 3 Agreement #6                       49       51                274
makeme(
  data = survey,
  dep = a_1:a_9,
  type = "cat_table_html",
  showNA = "never",
  sort_dep_by = ".upper",
  dep_last_n = 3
)
#> # A tibble: 3 × 4
#>   `Do you consent to the following?` `No (%)` `Yes (%)` `Total (N)`
#>   <fct>                              <chr>    <chr>           <int>
#> 1 Agreement #9                       54       46                269
#> 2 Agreement #7                       55       45                270
#> 3 Agreement #1                       60       40                275
```

- Exactly *n* questions are kept. Questions with the same result keep
  their order in `dep`.
- The first and the last never share a question, also when they are made
  by two calls as here. With fewer than 2*n* questions to choose from,
  the first take the first half, rounded up, and the last the rest.
- A question hidden for any of the crowds is not among those to choose
  from. The first crowd in `crowd` chooses the questions, and every
  crowd shows the same questions in the same order.
- This works for `cat_plot_html`, `cat_table_html`, `cat_plot_docx` and
  `cat_table_docx`.

## Where a group differs most

`sort_dep_reference` names a crowd to compare with, such as `"all"` for
the national result, and sorts the questions by how far the group is
from it, in the share, `.mean` or `.median` that `sort_dep_by` names.
With `sort_dep_difference = "absolute"` the size of the difference
counts, in either direction, so `dep_first_n` keeps the questions on
which Uni of A stands out most:

``` r

makeme(
  data = survey,
  dep = p_1:p_4,
  type = "cat_table_html",
  showNA = "never",
  crowd = c("target", "all"),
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
```

At Uni of A, 45% agree with the Green Party and 47% with the Red Party,
against 58% and 57% of everyone. The difference is chosen by the first
crowd in `crowd` that is not the reference, and the reference shows the
same questions. Without `dep_first_n` and `dep_last_n`,
`sort_dep_reference` keeps every question and only sorts them.

## The previous survey cycle

With both cycles in the data, `cycle_var` names the column of the cycle,
and `cycle_current` and `cycle_previous` its two values. Rows of other
cycles are left out. The cycle takes the place of `indep`, which cannot
be used with it: in a table, the current cycle comes first.

``` r

makeme(
  data = survey,
  dep = p_1:p_4,
  type = "cat_table_html",
  showNA = "never",
  cycle_var = "year",
  cycle_current = 2025,
  cycle_previous = 2023
)
#> # A tibble: 8 × 7
#>   To what extent do you ag…¹ year  Strongly disagree (%…² Somewhat disagree (%…³
#>   <ord>                      <fct> <chr>                  <chr>                 
#> 1 Red Party                  2025  19                     25                    
#> 2 Red Party                  2023  17                     25                    
#> 3 Green Party                2025  22                     24                    
#> 4 Green Party                2023  17                     22                    
#> 5 Yellow Party               2025  20                     18                    
#> 6 Yellow Party               2023  17                     23                    
#> 7 Blue Party                 2025  27                     16                    
#> 8 Blue Party                 2023  25                     21                    
#> # ℹ abbreviated names:
#> #   ¹​`To what extent do you agree or disagree to the following policies`,
#> #   ²​`Strongly disagree (%)`, ³​`Somewhat disagree (%)`
#> # ℹ 3 more variables: `Somewhat agree (%)` <chr>, `Strongly agree (%)` <chr>,
#> #   `Total (N)` <int>
```

In a figure each question gets a bar for each cycle, the current on top.
`side_columns = "change"` adds the change in the mean on the bar of the
current cycle, and `"change_pp"` the change in percentage points in the
categories of `sort_dep_by`, here the upper ones:

``` r

p <- makeme(
  data = survey,
  dep = p_1:p_4,
  showNA = "never",
  cycle_var = "year",
  cycle_current = 2025,
  cycle_previous = 2023,
  sort_dep_by = ".upper",
  side_columns = c("change", "change_pp")
)
```

``` r

girafe(p)
```

`cycle_display = "panel"` puts each cycle in a panel of its own instead.

Not every question can be compared: the wording may have changed, or the
question may be new. `cycle_comparable` lists the questions that can,
and the others are shown for the current cycle only. By default it is
every question in `dep`.

``` r

tbl <- makeme(
  data = survey,
  dep = p_1:p_4,
  type = "cat_table_html",
  showNA = "never",
  cycle_var = "year",
  cycle_current = 2025,
  cycle_previous = 2023,
  cycle_comparable = c("p_1", "p_2", "p_3")
)
tbl[1:3]
#> # A tibble: 7 × 3
#>   To what extent do you agree or disagree to the …¹ year  Strongly disagree (%…²
#>   <ord>                                             <fct> <chr>                 
#> 1 Red Party                                         2025  19                    
#> 2 Red Party                                         2023  17                    
#> 3 Green Party                                       2025  22                    
#> 4 Green Party                                       2023  17                    
#> 5 Yellow Party                                      2025  20                    
#> 6 Yellow Party                                      2023  17                    
#> 7 Blue Party                                        2025  27                    
#> # ℹ abbreviated names:
#> #   ¹​`To what extent do you agree or disagree to the following policies`,
#> #   ²​`Strongly disagree (%)`
```

The hide rules are applied to each cycle on its own. A question hidden
in the current cycle is not shown at all. Its previous cycle is shown
only when the question passes the rules in that cycle too, for the crowd
and for the crowds it follows, such as the target for the others. A
change column is empty when the previous cycle is not shown.

`dep_first_n`, `dep_last_n` and `sort_dep_reference` rank the questions
by the current cycle. Cycles work for `cat_plot_html`, `cat_table_html`,
`cat_plot_docx` and `cat_table_docx`, and with survey data.

## One number for each theme

The first page of a report often sums up each theme of the survey in one
number. `themes` says which questions belong to which theme, as a data
frame with the columns `theme` and `variable`, so it can come from a
spreadsheet:

``` r

themes <- data.frame(
  theme = c(rep("Habits", 4), rep("Policies", 4)),
  variable = c(paste0("e_", 1:4), paste0("p_", 1:4))
)
makeme(data = survey, type = "theme_table_html", themes = themes)
#> # A tibble: 2 × 3
#>   Theme     Mean     N
#>   <chr>    <dbl> <int>
#> 1 Habits     3     300
#> 2 Policies   2.7   300
```

Each respondent is scored first, over the questions of the theme they
answered, and the score of the theme is the mean over the respondents.
By default the score is the mean of the level codes. Habits are asked on
a scale of five categories and policies on one of four, so these two
means cannot be compared with each other. `theme_score = "share"` gives
the share of positive answers instead, which can. `theme_positive` names
the positive categories, as a vector for all themes, or as a data frame
with the columns `theme` and `category`:

``` r

p <- makeme(
  data = survey,
  type = "theme_plot_html",
  themes = themes,
  theme_score = "share",
  theme_positive = c("Often", "Very often", "Somewhat agree", "Strongly agree")
)
```

``` r

girafe(p)
```

- A respondent is scored after answering at least `theme_min_answered`
  of the theme’s questions, by default half of them. `NA` and
  `categories_treated_as_na` are not answers.
- The hide rules hide questions as usual, and a theme is scored from the
  questions left. It is hidden when none are left, or when fewer
  respondents are scored than `hide_for_crowd_if_valid_n_below`.
- With several crowds there is one output for each, as for the other
  types. `indep` is not supported.

## Telling the reader what is not shown

When a hide rule removes a question, the figure has a bar less, or
nothing at all, and the reader cannot tell why. With
`record_hidden = TRUE` the result of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
carries a record of what each crowd does not show, and
[`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md)
turns it into a sentence:

``` r

plots <- makeme(
  data = survey,
  dep = b_1:b_3,
  crowd = c("target", "others"),
  hide_for_crowd_if_category_n_below = 5,
  record_hidden = TRUE
)
hidden_note(plots, crowd = "target")
#> [1] "Not shown, as too few have answered or the answers vary too little: Beijing."
```

When nothing at all is left, the note says so without naming questions:

``` r

nothing <- makeme(
  data = survey,
  dep = b_1:b_3,
  crowd = "target",
  hide_for_crowd_if_valid_n_below = 100,
  record_hidden = TRUE
)
hidden_note(nothing)
#> [1] "Not shown, as too few have answered or the answers vary too little."
```

The note never states a number of answers. Its wording comes from the
`translations` entries `hidden_note`, `hidden_note_some_prefix` and
`hidden_note_some_suffix`, and a question is named by the part of its
label after `label_separator`. When every question is shown, the note is
`""`. In a report, print it in a chunk of its own after the figure, with
`output: asis` so that it becomes a paragraph of the text. The chunk
then prints nothing when there is nothing to say:

```` markdown
```{r}
#| output: asis
cat(hidden_note(plots, crowd = "target"))
```
````

Keep that chunk outside a chunk with `panel: tabset`, where Quarto
leaves out text that is not under a tab heading.
