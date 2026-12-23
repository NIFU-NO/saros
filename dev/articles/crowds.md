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
#> # A tibble: 3 × 5
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>             <int>
#> 1 Beijing         48               48          3                    66
#> 2 Brussels        47               45          8                    66
#> 3 Budapest        42               48          9                    66
#> 
#> $Others
#> # A tibble: 3 × 5
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>             <int>
#> 1 Beijing         41               47          11                  234
#> 2 Brussels        48               41          11                  234
#> 3 Budapest        47               45          7                   234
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
#> # A tibble: 3 × 5
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>             <int>
#> 1 Beijing         48               48          3                    66
#> 2 Brussels        47               45          8                    66
#> 3 Budapest        42               48          9                    66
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
#> [1] "The statement Beijing shows A lot responses are less common in the target group (0.03) compared to others (0.11)."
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
#> [1] "Beijing: 0.03 at Uni of A answered A lot, fewer than the 0.11 elsewhere."
```

`n_highest_categories` widens the comparison to the top two or more
categories, and `flip_to_lowest_categories = TRUE` compares the lowest
instead.

## Hiding what rests on too few respondents

A group can be small enough that a figure would show how individuals
answered. Six arguments of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
hide a variable for a crowd:

| Argument | Hides the variable for a crowd when | Default |
|----|----|----|
| `hide_for_crowd_if_valid_n_below` | fewer respondents than this answered it | `0` |
| `hide_for_crowd_if_category_k_below` | fewer categories than this were chosen | `2` |
| `hide_for_crowd_if_category_n_below` | a chosen category has fewer respondents than this. Not for numeric questions | `0` |
| `hide_for_crowd_if_cell_n_below` | a combination of `dep` and `indep` that occurs has fewer respondents than this. Not for numeric questions | `0` |
| `hide_for_crowd_if_indep_n_below` | a category of `indep` has fewer respondents with an answer than this | `0` |
| `hide_for_crowd_if_other_answers_n_below` | fewer respondents than this gave another answer than the most common one, in the crowd or in a category of `indep` | `0` |

With the defaults, the only variable hidden is one where everyone in the
crowd gave the same answer. No number of respondents is too small to
show until you set a threshold; [Choosing
thresholds](#choosing-thresholds) suggests some.

At Uni of A two respondents answered “A lot” for Beijing, five for
Brussels and six for Budapest. Asking for at least five in every chosen
category therefore hides Beijing for the target:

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
#> 1 Brussels        47               45          8                    66
#> 2 Budapest        42               48          9                    66
#> 
#> $Others
#> # A tibble: 2 × 5
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>             <int>
#> 1 Brussels        48               41          11                  234
#> 2 Budapest        47               45          7                   234
#> 
#> $All
#> # A tibble: 3 × 5
#>   .variable_label `Not at all (%)` `A bit (%)` `A lot (%)` `Total (N)`
#>   <ord>           <chr>            <chr>       <chr>             <int>
#> 1 Beijing         43               48          9                   300
#> 2 Brussels        48               42          10                  300
#> 3 Budapest        46               46          8                   300
```

Beijing is gone for the others as well, although 26 of them answered “A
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
#> 1 Brussels        48               42          10                  300
#> 2 Budapest        46               46          8                   300
```

The same idea extends to the categories of `indep`. With `indep` as
field of study and universities as the groups, a university has little
use for the fields it does not offer. Setting
`hide_indep_cat_for_all_crowds_if_hidden_for_crowd = TRUE` together with
`hide_for_all_crowds_if_hidden_for_crowd = "target"` removes those
categories from the other crowds.

## Choosing thresholds

What is safe to publish depends on the survey, the groups and the
readers, so the owner of the data decides. For a public report on groups
such as universities or study programmes, start with these, set once at
the top of the document:

``` r

global_settings_set(
  new = list(
    hide_for_crowd_if_valid_n_below = 10,
    hide_for_crowd_if_indep_n_below = 10,
    hide_for_crowd_if_cell_n_below = 3,
    hide_for_crowd_if_other_answers_n_below = 2
  ),
  fn_name = "makeme"
)
```

They follow the rules that statistical offices, data archives and school
authorities have in common:

| Output | Common rule |
|----|----|
| Frequencies for a group | At least 10 respondents. Not all in one category. No cells of 1 or 2 |
| Cross table by a background variable | At least 10 respondents in each background group. Cells of at least 3. No group with all, or 90 % or more, in one category |
| Mean | At least 10 respondents behind each value |
| Median | At least 20 respondents |
| Minimum, maximum, outliers | Not shown |
| Groups that overlap | Hide a second group, or the total, too |
| Sensitive questions, such as bullying | At least 30 respondents. A suggestion, see [below](#sensitive-questions) |

The numbers are conventions. Three is the only threshold with a
statistical basis, and “ten is popular because it is popular” (Ritchie
2022). European guidelines for research output use 10 as a rule of thumb
for each cell and each statistic, and 90 % for the largest share of a
row or column (Bond et al. 2015). Statistics Netherlands (2026) uses the
same two and asks for 20 respondents behind a median. For tables from
surveys, Statistics Sweden (2015) advises that the group should usually
have no fewer than 10. The UK National Student Survey hides results for
fewer than 10 respondents (Office for Students 2026), and 10 is the
group size that American education authorities use most (Seastrom 2010).
The Norwegian pupil survey hides small counts in groups under 20, and
any question to which all pupils gave the same answer
(Utdanningsdirektoratet 2025).

For the other rules of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md):

- A number of respondents does not protect a group in which everyone
  gave the same answer: whoever knows that a person is in the group then
  knows the answer (Machanavajjhala et al. 2007).
  `hide_for_crowd_if_other_answers_n_below = 1` hides such a question,
  and `2` also one where all but one gave the same answer, since that
  one person then knows what all the others answered. It is a number and
  not a share, so that a large group in which 95 % agree is still shown.
  `hide_for_crowd_if_category_k_below = 2`, the default, does the same
  as `1` for the crowd, but does not look at the categories of `indep`.
- The rules on `indep` hide the whole question when one category is too
  small, since that category could often be worked out from the total.
  Merge small categories first, or leave out `indep` for small groups.
- `hide_for_crowd_if_category_n_below` hides a whole question for one
  rare answer, in a group of any size. Set it to `3` for small groups
  and [sensitive questions](#sensitive-questions).
- `hide_for_crowd_if_valid_prop_below` hides a question that too few of
  the group answered. That guards against results that do not represent
  the group, not against recognising respondents. The more of a group
  that answered, the easier it is to know who is behind a result.

### Sensitive questions

Some answers do more harm than others when they can be traced to a
person: bullying, harassment, health. For such questions we suggest at
least 30 respondents in a group, and at least 3 in each category that
someone chose.

The 30 rests on one source. The Norwegian pupil survey hides counts of 1
to 5 pupils in groups under 30 for questions on bullying, and in groups
under 20 for other questions (Utdanningsdirektoratet 2025). To hide the
whole question for every group under 30, as
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
does, is stricter.

Each threshold can differ between questions. List the sensitive ones
once, and use the list in each threshold. The number without a name is
for all the other questions:

``` r

sensitive <- c("bullying_1", "bullying_2", "harassment")

global_settings_set(
  new = list(
    hide_for_crowd_if_valid_n_below =
      c(setNames(rep(30, length(sensitive)), sensitive), 10),
    hide_for_crowd_if_category_n_below =
      c(setNames(rep(3, length(sensitive)), sensitive), 0)
  ),
  fn_name = "makeme"
)
```

The names are columns of the data. A name that is not a column stops
with an error, so a misspelled question is not left unprotected. A call
that does not use a question ignores its threshold. In a project made
with saros.base, the [display
rules](https://nifu-no.github.io/saros.base/dev/reference/read_display_rules.html)
of a report take thresholds by question in the same way.

### What the rules do not cover

- The interval outputs leave out the minimum, the maximum and the
  outliers (`show_extremes = FALSE`), and the median of groups with
  fewer than 20 answers (`hide_median_if_n_below = 20`). But the
  coloured shape in a box plot still ends at the smallest and the
  largest answer. Use `int_table_html` when those must not be seen.
- The rules see one call. When a group is hidden in its own report, but
  counted among everyone in all the reports, readers with several
  reports may find its result by subtraction.

### Keeping a record

With `hide_log` set, each rendered document writes a log of the
questions that were hidden, and of the thresholds in every call, also
when nothing was hidden:

``` r

global_settings_set(new = list(hide_log = "logs"), fn_name = "makeme")

# After rendering
read_hide_log("logs")
read_hide_log("logs", what = "settings")
```

The log holds the values that the rules keep from the readers, so do not
publish it. See the section *Hide log* of
[`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

### Sources

- Bond, S., Brandt, M. & de Wolf, P.-P. (2015). *Guidelines for the
  checking of output based on microdata research*. Data without
  Boundaries, D11.8.
  <https://cros.ec.europa.eu/system/files/2024-02/Output-checking-guidelines.pdf>
- Machanavajjhala, A., Kifer, D., Gehrke, J. & Venkitasubramaniam, M.
  (2007). ℓ-diversity: Privacy beyond k-anonymity. *ACM Transactions on
  Knowledge Discovery from Data* 1(1), article 3.
  <https://doi.org/10.1145/1217299.1217302>
- Office for Students (2026). *Technical algorithms for 2026 National
  Student Survey measures*.
  <https://www.officeforstudents.org.uk/media/z2yg5j3h/technical-algorithms-for-2026-nss.pdf>
- Ritchie, F. (2022). “10 is the safest number that there’s ever been”.
  *Transactions on Data Privacy* 15(2), 109–140.
  <http://www.tdp.cat/issues21/abs.a445a21.php>
- Seastrom, M. (2010). *Statistical Methods for Protecting Personally
  Identifiable Information in Aggregate Reporting*. NCES 2011-603.
  <https://nces.ed.gov/pubs2011/2011603.pdf>
- Statistics Netherlands (2026). *Guidelines for microdata environment
  output*.
  <https://www.cbs.nl/-/media/cbs-op-maat/zelf-onderzoek-doen/microdataportaal/guidelines-on-output-of-the-microdataenvironment-of-cbs-version-january-2026.pdf>
- Statistics Sweden (2015). *Handbok i statistisk röjandekontroll*.
  <https://scb.se/contentassets/0cd92207266d40eb8829244d51d90b94/handbok-i-statistisk-rojandekontroll.pdf>
- Utdanningsdirektoratet (2025). *Visning av resultater og
  skjermingsregler*.
  <https://www.udir.no/tall-og-forskning/brukerundersokelser/elevundersokelsen/visning-av-resultater-og-skjermingsregler/>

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
