# Understanding Saros architecture and constructing extensions

``` r

library(saros)
```

## Scope

This article is for those who want to know what
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
does between the call and the figure or table it returns, to add a
`type` of their own, or to contribute to saros. It assumes that you know
R functions, lists and S3 methods.

saros makes the figures and tables inside a Quarto document. Setting up
a report project, drafting its chapters and rendering it belong to
[saros.base](https://nifu-no.github.io/saros.base/). The chapters that
saros.base drafts call saros functions, such as
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
[`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md),
[`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
and
[`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md),
so a change to these changes every report drafted with it.

## What `makeme()` does

A call such as

``` r

makeme(
  data = ex_survey,
  dep = b_1:b_3,
  indep = x1_sex,
  type = "cat_table_html"
)
#> # A tibble: 6 × 6
#>   How much do you like living …¹ Gender `Not at all (%)` `A bit (%)` `A lot (%)`
#>   <ord>                          <fct>  <chr>            <chr>       <chr>      
#> 1 Beijing                        Males  42               48          11         
#> 2 Beijing                        Femal… 44               48          8          
#> 3 Brussels                       Males  51               38          11         
#> 4 Brussels                       Femal… 45               46          9          
#> 5 Budapest                       Males  48               44          8          
#> 6 Budapest                       Femal… 45               48          7          
#> # ℹ abbreviated name: ¹​`How much do you like living in`
#> # ℹ 1 more variable: `Total (N)` <int>
```

goes through five steps.

1.  **The arguments.** Each argument is taken from the call, else from
    the global settings, else from the default in
    [`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
    Each is then checked, and an invalid value stops with an error that
    names the argument, says what it must be and shows what was
    supplied.
2.  **The variables.** `dep` and `indep` are selected with tidyselect,
    as in
    [`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html),
    and become character vectors of column names. A survey design from
    srvyr is also accepted: the variables are selected from its data,
    and the counts and statistics are weighted.
3.  **The crowds.** `crowd` asks for one or more groups of respondents:
    `"all"`, the `"target"` group named by `mesos_var` and
    `mesos_group`, and the `"others"`. For each crowd, the
    `hide_for_crowd_if_*` rules decide which questions and which
    categories of `indep` rest on too few answers and are left out. See
    the article [Reporting on one group: crowds and mesos
    reports](https://nifu-no.github.io/saros/dev/articles/crowds.md).
4.  **The content of each crowd.** For each crowd,
    [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
    takes the rows of the crowd and the questions that are not hidden
    for it. It summarises them, and calls the generic
    [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
    with the `type`, the data, the summary and every other argument. The
    method for the `type` makes the figure or table.
5.  **The result.** A call for one crowd returns what the method
    returned. A call for several returns a list with one element per
    crowd, named after the crowds in the language of `translations`. A
    crowd whose questions are all hidden is left out of that list.

## Types are methods of `make_content()`

`type` names a method of the generic
[`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md):
`type = "cat_table_html"` calls `make_content.cat_table_html()`. The
types are the methods that are registered when you call
[`get_makeme_types()`](https://nifu-no.github.io/saros/dev/reference/get_makeme_types.md):

``` r

get_makeme_types()
#>  [1] "cat_plot_docx"      "cat_plot_html"      "cat_table_docx"    
#>  [4] "cat_table_html"     "chr_table_docx"     "chr_table_html"    
#>  [7] "int_plot_docx"      "int_plot_html"      "int_table_html"    
#> [10] "sigtest_table_html" "theme_plot_html"    "theme_table_html"
```

The built-in types follow a pattern. The first part says what the
questions are: `cat` for categorical, `int` for numeric, `chr` for open
answers. The middle part says what is made, a `plot` or a `table`. The
last part says what for: `html` for a Quarto document, and `docx` for a
chart or table made for Word. See
[`?get_makeme_types`](https://nifu-no.github.io/saros/dev/reference/get_makeme_types.md)
for each of them.

## A type of your own

A method of
[`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
adds a type to
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).
It takes the argument `type` and `...`. This one makes a table of how
many answered each question:

``` r

answered_table <- function(type, ...) {
  dots <- list(...)
  data <- dots[["data"]]
  dep <- dots[["dep"]]
  data.frame(
    question = dep,
    answered = vapply(dep, function(v) sum(!is.na(data[[v]])), integer(1)),
    row.names = NULL
  )
}
```

Register it as the method for a type, here `"answered_table_html"`:

``` r

.S3method("make_content", "answered_table_html", answered_table)
"answered_table_html" %in% get_makeme_types()
#> [1] TRUE
```

and
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
takes the new type, with everything else that it does, such as the
crowds:

``` r

makeme(
  data = ex_survey,
  dep = b_1:b_3,
  type = "answered_table_html",
  crowd = c("target", "others"),
  mesos_var = "f_uni",
  mesos_group = "Uni of A"
)
#> $Target
#>   question answered
#> 1      b_1       66
#> 2      b_2       66
#> 3      b_3       66
#> 
#> $Others
#>   question answered
#> 1      b_1      234
#> 2      b_2      234
#> 3      b_3      234
```

In a package, register the method in its `NAMESPACE` instead, with the
roxygen tag `@exportS3Method saros::make_content` above the function,
here named `make_content.answered_table_html`.

### What a method gets

`...` holds every argument of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
with a value, and three that
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
prepares for it:

| Argument | Holds |
|----|----|
| `dep`, `indep` | The names of the columns, as character vectors. `dep` does not hold the questions hidden for the crowd |
| `data` | The rows of the crowd, and only the columns that the arguments of [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md) name: `dep`, `indep`, `mesos_var`, `mesos_parent_var`, `cycle_var` and `hide_coverage_unit_var` |
| `data_summary` | The questions summarised for the crowd, one row per question, category and group of `indep` |
| `main_question` | The start of the labels of the questions, before `label_separator`, that they share, for a title |

Any other column that a method needs must be named by one of these
arguments.

`data_summary` depends on the questions. For categorical questions it
has the counts and proportions that the built-in categorical types draw,
with the labels and the order of the questions and categories:

``` r

show_summary <- function(type, ...) {
  dots <- list(...)
  dots[["data_summary"]]
}
.S3method("make_content", "summary_html", show_summary)

smry <- makeme(data = ex_survey, dep = b_1:b_2, indep = x1_sex, type = "summary_html")
names(smry)
#>  [1] ".variable_name"            ".variable_position"       
#>  [3] ".variable_label"           ".category"                
#>  [5] ".count"                    ".count_se"                
#>  [7] ".count_per_dep"            ".count_per_dep_se"        
#>  [9] ".count_per_indep_group"    ".count_per_indep_group_se"
#> [11] ".proportion"               ".proportion_se"           
#> [13] ".mean"                     ".mean_se"                 
#> [15] ".median"                   "x1_sex"                   
#> [17] ".data_label"               ".comb_categories"         
#> [19] ".sum_value"                ".variable_label_prefix"   
#> [21] ".dep_order"                ".indep_order"             
#> [23] ".category_order"
head(smry[c(".variable_label", "x1_sex", ".category", ".count", ".proportion")])
#>   .variable_label  x1_sex  .category .count .proportion
#> 1         Beijing   Males Not at all     63  0.41721854
#> 2         Beijing   Males      A bit     72  0.47682119
#> 3         Beijing   Males      A lot     16  0.10596026
#> 4         Beijing Females Not at all     66  0.44295302
#> 5         Beijing Females      A bit     71  0.47651007
#> 6         Beijing Females      A lot     12  0.08053691
```

For numeric questions it has statistics instead:

``` r

smry <- makeme(data = ex_survey, dep = c_1:c_2, type = "summary_html")
smry[c(".variable_name", "mean", "sd", "median", "n_valid", "n_miss")]
#> # A tibble: 2 × 6
#>   .variable_name  mean    sd median n_valid n_miss
#>   <chr>          <dbl> <dbl>  <dbl>   <int>  <int>
#> 1 c_1             20.5  4.79   20.6     300      0
#> 2 c_2             19.9  4.66   20       300      0
```

### Practical advice

- **Read the arguments with `[[`, not `$`.** An argument set to `NULL`
  is not in `...`, and `$` on a list matches the start of a longer name:
  without `data`, `dots$data` gives `dots$data_summary`.
  `dots[["data"]]` gives `NULL`.
- **Return what the rest of the report expects.** In the built-in types,
  an `html` plot is a ggplot2 object, which
  [`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
  makes interactive, and an `html` table is a data frame. The chapters
  that saros.base drafts pass the `$data` of a figure to
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md),
  which writes it to a file for download, so it should hold only what a
  reader may download.
- **Keep the method to the drawing.** The crowds, the hiding rules, the
  sorting of the questions and the labels are done before the method is
  called, and are the same for every type.

## Global settings

[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
sets arguments of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
for every call that follows in the R session, such as for every chunk of
a chapter. An argument in the call still wins:

``` r

global_settings_set(new = list(digits = 2, data_label = "proportion"), quiet = TRUE)
global_settings_get()[c("digits", "data_label")]
#> $digits
#> [1] 2
#> 
#> $data_label
#> [1] "proportion"

makeme(data = ex_survey, dep = b_1, type = "cat_table_html", data_label = "count")
#> # A tibble: 1 × 4
#>   `Not at all` `A bit` `A lot` `Total (N)`
#>   <chr>        <chr>   <chr>         <int>
#> 1 129          143     28              300

global_settings_reset(quiet = TRUE)
```

[`global_settings_reset()`](https://nifu-no.github.io/saros/dev/reference/global_settings_reset.md)
returns to the defaults of
[`?makeme`](https://nifu-no.github.io/saros/dev/reference/makeme.md). A
few other functions, such as
[`girafe()`](https://nifu-no.github.io/saros/dev/reference/girafe.md)
and
[`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md),
have settings of their own, set with `fn_name`.

## Contributing to saros

The source is at <https://github.com/NIFU-NO/saros>. A change starts
with an issue, and reaches the branch `main` through a pull request.

- **Two release lines.** `main` holds the 2.x versions. The branch `v1`
  holds the 1.x versions, and receives bug fixes only, with the same
  output for the same call.
- **Tests.** Each fix or feature comes with tests in `tests/testthat/`,
  in a file named after its issue, such as
  `test-issue-736-empty-docx-plots.R`. A test should fail without the
  change. Run the whole suite before a pull request, as a change in a
  shared helper can break a type that its own tests do not reach.
- **NEWS.** Each change has an entry in `NEWS.md`, with the number of
  its issue. A change in the output of a call, or a removed or renamed
  argument, is listed under *Breaking changes*, with what changes for
  code written for 1.x. A removed or renamed argument stops with an
  error that says what replaced it, instead of being ignored.
- **Documentation.** The help pages are written with roxygen2 in `R/`.
  Run `roxygen2::roxygenise()` after changing them.
