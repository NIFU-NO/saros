# Reporting on one group: crowds and mesos reports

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

A *mesos* report is the main report filtered to one group, such as one
university, and set against the rest. This article covers what that
means for a single figure or table made with
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md):

- choosing whose answers to show, with `crowd`,
- naming the group once for the whole document,
- putting the group and the rest next to each other,
- hiding results that rest on too few respondents.

It does not cover producing one report per group: the folders, the
parameters each report is rendered with, and who gets access to which
report. That belongs to
[saros.base](https://nifu-no.github.io/saros.base/); see `setup_mesos()`
there, and [Macro, mesos and
micro](https://nifu-no.github.io/saros.base/articles/vig_00_about_saros.html#macro-mesos-and-micro)
in its introduction.

The examples use `ex_survey`, where the column `f_uni` holds the
university of each respondent. Uni of A plays the group that the report
is written for.

## The three crowds

Three arguments of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
decide whose answers go into an output:

| Argument      | Holds                                                     |
|---------------|-----------------------------------------------------------|
| `mesos_var`   | The name of the column with the groups, as a string       |
| `mesos_group` | The value in that column of the group reported on         |
| `crowd`       | Which respondents to show: one or more of the three below |

| `crowd`    | Respondents                                  |
|------------|----------------------------------------------|
| `"all"`    | Everyone. This is the default                |
| `"target"` | Those whose `mesos_var` equals `mesos_group` |
| `"others"` | Those with any other value of `mesos_var`    |

A respondent with no value for `mesos_var` is in neither the target nor
the others, only in `"all"`.

``` r

tbls <- makeme(
  data = ex_survey,
  dep = b_1:b_3,
  type = "cat_table_html",
  crowd = c("target", "others"),
  mesos_var = "f_uni",
  mesos_group = "Uni of A"
)
tbls
#> $Target
#> # A tibble: 3 × 6
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `NA (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>       <chr>          <int>
#> 1 Budapest        42               48          9           ""                66
#> 2 Brussels        47               45          8           ""                66
#> 3 Bejing          48               48          3           ""                66
#> 
#> $Others
#> # A tibble: 3 × 6
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `NA (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>       <chr>          <int>
#> 1 Budapest        47               45          7           ""               234
#> 2 Brussels        48               41          11          ""               234
#> 3 Bejing          41               47          11          ""               234
```

A call for several crowds returns a named list with one output per
crowd, in the order they have in `crowd`. A call for a single crowd
returns the output itself.

`"target"` and `"others"` need both `mesos_var` and `mesos_group`.
Without them the call stops:

``` r

makeme(data = ex_survey, dep = b_1:b_3, crowd = "target")
#> Error in `makeme()`:
#> ! `mesos_var` and `mesos_group` must be specified (as strings) when
#>   `crowd` contains "'target'", "'others'" or "'parent'".
```

## Naming the group once

Every chunk of a mesos report concerns the same group. Instead of
repeating `mesos_var` and `mesos_group` in each call, set them once at
the top of the document. This needs saros 1.6.3 or later.

``` r

global_settings_set(
  new = list(mesos_var = "f_uni", mesos_group = "Uni of A"),
  fn_name = "makeme",
  quiet = TRUE
)
```

Each
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
call after that only says which crowds it wants:

``` r

makeme(data = ex_survey, dep = b_1:b_3, type = "cat_table_html", crowd = "target")
#> # A tibble: 3 × 6
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `NA (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>       <chr>          <int>
#> 1 Budapest        42               48          9           ""                66
#> 2 Brussels        47               45          8           ""                66
#> 3 Bejing          48               48          3           ""                66
```

The group is usually a parameter of the document, so that the same file
can be rendered for every group. The setting then reads
`mesos_group = params$mesos_group`. The parameters are declared in the
YAML header of the document or, in a project set up with saros.base, in
the `_metadata.yml` of each group’s folder:

``` yaml
params:
  mesos_var: "f_uni"
  mesos_group: "Uni of A"
```

The setting belongs to
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
[`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md),
described below, takes `mesos_var` and `mesos_group` as arguments of its
own.

## Naming the crowds

The names in the list are `Target`, `Others` and `All`. They become the
titles of the tabs in the report, so a reader is better served by the
name of the group. Change them with the `translations` argument, in the
call or in
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md):

``` r

tbls <- makeme(
  data = ex_survey,
  dep = b_1:b_3,
  type = "cat_table_html",
  crowd = c("target", "others"),
  translations = list(
    crowd_target = "Uni of A",
    crowd_others = "Other universities"
  )
)
names(tbls)
#> [1] "Uni of A"           "Other universities"
```

The third entry is `crowd_all`. Code that picks one crowd out of the
list has to use the new name: `tbls$Target` is now
`` tbls$`Uni of A` ``.

## Showing the crowds in the document

[`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
prints each plot in the list under a heading of its own. In a chunk with
the options `output: asis` and `panel: tabset`, Quarto turns those
headings into tabs:

```` markdown
```{r}
#| output: asis
#| panel: tabset
plots <- makeme(
  data = ex_survey,
  dep = b_1:b_3,
  crowd = c("target", "others")
)
crowd_plots_as_tabset(plots)
```
````

Each tab holds the interactive plot, at a height that fits its content,
followed by a line with its N. `save = TRUE` adds links to that line for
downloading the plot and the data behind it.

This site cannot show Quarto tabs, so here are the two plots that the
tabs would hold.

``` r

plots <- makeme(
  data = ex_survey,
  dep = b_1:b_3,
  crowd = c("target", "others")
)
```

**Target**

``` r

girafe(plots$Target)
```

**Others**

``` r

girafe(plots$Others)
```

Tables work the same way, with
[`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md)
in a chunk with the same two options. It prints each table with
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html); pass
another function as `table_fn`, for instance `gt::gt`, to change that.

[`crowd_output()`](https://nifu-no.github.io/saros/dev/reference/crowd_output.md)
takes either kind of list and calls the function that fits. Only use it
in a document that is being rendered: run in the console, it writes the
output to a Word file, `crowd_output.docx` in the working directory
unless `path` says otherwise.

## The number of respondents

[`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
gives the N for a caption or a sentence. With `mesos_var` and
`mesos_group` it counts the target group. Set `crowd` to count the
others, or everyone:

``` r

n_range(
  data = ex_survey, dep = b_1:b_3,
  mesos_var = "f_uni", mesos_group = "Uni of A"
)
#> 66
n_range(
  data = ex_survey, dep = b_1:b_3,
  mesos_var = "f_uni", mesos_group = "Uni of A", crowd = "others"
)
#> 234
```

When the variables have different numbers of respondents, the result is
a range such as `[58-66]`. In the text of a document it goes into an
inline expression:

``` markdown
Uni of A has `{r} n_range(data = ex_survey, dep = b_1:b_3, mesos_var = "f_uni", mesos_group = "Uni of A")` respondents.
```

[`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
reads the N from a plot that already exists, which saves repeating the
arguments:

``` r

n_range2(plots$Others)
#> 234
```

## Sentences that compare the crowds

[`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
writes a sentence for each variable on which two crowds differ. By
default it compares the share that chose the highest category, and
writes a sentence when the shares differ by more than `min_prop_diff`,
which is `0.10`, or 10 percentage points.

``` r

txt_from_cat_mesos_plots(plots)
#> character(0)
txt_from_cat_mesos_plots(plots, min_prop_diff = 0.05)
#> [1] "For Bejing, the target group has a lower proportion of respondents (0.03) than all others (0.11) who answered A lot."
```

No variable differs by 10 percentage points here, so the first call
returns nothing. With the threshold at 5, one variable does.

Three things are worth knowing:

- The function compares the first two plots in the list, and its
  sentences call the first one the target group. Keep
  `crowd = c("target", "others")` in that order.
- The wording is drawn at random from three templates, so that a report
  with many such sentences does not repeat itself. Rendering again can
  change the wording, never the numbers.
- It needs plots. Given tables, it stops with an error.

Supply your own templates to change the wording or the language.
`glue_str_pos` is used when the first crowd has the larger share and
`glue_str_neg` when it has the smaller:

``` r

txt_from_cat_mesos_plots(
  plots,
  min_prop_diff = 0.05,
  glue_str_pos = "{var}: {group_1} at Uni of A answered {selected_categories}, more than the {group_2} elsewhere.",
  glue_str_neg = "{var}: {group_1} at Uni of A answered {selected_categories}, fewer than the {group_2} elsewhere."
)
#> [1] "Bejing: 0.03 at Uni of A answered A lot, fewer than the 0.11 elsewhere."
```

`n_highest_categories` widens the comparison to the top two or more
categories, and `flip_to_lowest_categories = TRUE` compares the lowest
instead.

## Hiding what rests on too few respondents

A group can be small enough that a figure would show how individuals
answered. Four arguments of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
hide a variable for a crowd:

| Argument | Hides the variable for a crowd when | Default |
|----|----|----|
| `hide_for_crowd_if_valid_n_below` | fewer respondents than this answered it | `0` |
| `hide_for_crowd_if_category_k_below` | fewer categories than this were chosen | `2` |
| `hide_for_crowd_if_category_n_below` | a chosen category has fewer respondents than this | `0` |
| `hide_for_crowd_if_cell_n_below` | a combination of `dep` and `indep` that occurs has fewer respondents than this | `0` |

With the defaults, the only variable hidden is one where everyone in the
crowd gave the same answer. No number of respondents is too small to
show until you set a threshold.

At Uni of A two respondents answered “A lot” for Bejing, five for
Brussels and six for Budapest. Asking for at least five in every chosen
category therefore hides Bejing for the target:

``` r

tbls <- makeme(
  data = ex_survey,
  dep = b_1:b_3,
  type = "cat_table_html",
  showNA = "never",
  crowd = c("target", "others", "all"),
  hide_for_crowd_if_category_n_below = 5
)
tbls
#> $Target
#> # A tibble: 2 × 5
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>             <int>
#> 1 Budapest        42               48          9                    66
#> 2 Brussels        47               45          8                    66
#> 
#> $Others
#> # A tibble: 2 × 5
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>             <int>
#> 1 Budapest        47               45          7                   234
#> 2 Brussels        48               41          11                  234
#> 
#> $All
#> # A tibble: 3 × 5
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>             <int>
#> 1 Budapest        46               46          8                   300
#> 2 Brussels        48               42          10                  300
#> 3 Bejing          43               48          9                   300
```

Bejing is gone for the others as well, although 26 of them answered “A
lot”. The others are there to be compared with the target, so a variable
hidden for the target is always hidden for the others, also in a call
that asks for the others alone. It is still shown for everyone.
`hide_for_all_crowds_if_hidden_for_crowd = "target"` hides it there too:

``` r

tbls <- makeme(
  data = ex_survey,
  dep = b_1:b_3,
  type = "cat_table_html",
  showNA = "never",
  crowd = c("target", "others", "all"),
  hide_for_crowd_if_category_n_below = 5,
  hide_for_all_crowds_if_hidden_for_crowd = "target"
)
tbls$All
#> # A tibble: 2 × 5
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>             <int>
#> 1 Budapest        46               46          8                   300
#> 2 Brussels        48               42          10                  300
```

The same idea extends to the categories of `indep`. With `indep` as
field of study and universities as the groups, a university has little
use for the fields it does not offer. Setting
`hide_indep_cat_for_all_crowds_if_hidden_for_crowd = TRUE` together with
`hide_for_all_crowds_if_hidden_for_crowd = "target"` removes those
categories from the other crowds.

## When a crowd has nothing left to show

A crowd for which every variable is hidden is left out of the result. A
call for several crowds still returns a list, which then holds the
crowds that are left:

``` r

one_left <- makeme(
  data = ex_survey,
  dep = b_1:b_3,
  crowd = c("target", "all"),
  hide_for_crowd_if_valid_n_below = 100
)
names(one_left)
#> [1] "All"
```

Uni of A has 66 respondents, so only the plot for everyone remains, and
[`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
makes a single tab for it. A document rendered for many groups therefore
needs no special case for the groups in which a crowd is hidden.

This needs saros 1.6.3 or later. Earlier versions return the plot itself
when one crowd is left, and
[`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
stops when it is given a plot and not a list. Adding
`simplify_output = FALSE` to the call gives the list in every version.

When no crowd has anything to show, the result is an empty data frame.
[`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
and
[`crowd_tables_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_tables_as_tabset.md)
then print nothing.
[`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md)
returns no sentence, without a warning, when fewer than two crowds are
left to compare.
[`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md)
can tell the reader why (saros 2.0.0.9000 and later).
