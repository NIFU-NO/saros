# Table with the Key Figures of a Mesos Group

A mesos report often opens with facts about the group, such as the
number of students, the number invited and the response rate.
`key_figures()` takes one table with the figures of all groups, and
gives those of the group the report is about.

## Usage

``` r
key_figures(data, mesos_var = NULL, mesos_group = NULL, total = FALSE)
```

## Arguments

- data:

  *Figures of all groups*

  `obj:<data.frame>` // Required

  One row for each figure of each group, in the columns:

  - `mesos_var`: the mesos variable, as in the argument `mesos_var`.

  - `mesos_group`: the group, as in the argument `mesos_group`. `NA` for
    the total.

  - `title`: the name to show for the group, which can differ from its
    value, such as for a programme code. With `NA`, the value is shown.

  - `label`: what the figure is, such as `"Response rate"`.

  - `value`: the figure as it is to be shown, such as `"45 %"`.

  Numbers are shown as they are, without rounding.

- mesos_var, mesos_group:

  *The group to show*

  `scalar<character>` // *default:* `NULL` (`optional`)

  As in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  often `params$mesos_var` and `params$mesos_group`. Without
  `mesos_group`, as in a national report, the total is shown. A row of
  the total with `NA` in the column `mesos_var` belongs to every mesos
  variable.

- total:

  *Whether to show the total beside the group*

  `scalar<logical>` // *default:* `FALSE` (`optional`)

## Value

A data frame to print, for instance with `gt::gt()` or
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html). It has a
row for each figure, in the order of `data`. The first column has the
labels, and the next the figures of the group, headed by its title. With
`total = TRUE` the last column has the total. A figure that only one of
them has leaves an empty cell.

Without any figures to show, there is a warning that names the group,
and the data frame has one cell, which tells the reader so.

The heading of the labels, the heading of the total and the text for the
reader are the `translations` entries `table_heading_key_figure`,
`crowd_all` and `key_figures_none` of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
as set with
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
or
[`global_settings_set_language()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set_language.md).

## Examples

``` r
figures <- data.frame(
  mesos_var = "f_uni",
  mesos_group = rep(c("Uni of A", "Uni of B", NA), each = 2),
  title = rep(c("University of A", "University of B", NA), each = 2),
  label = c("Invited", "Response rate"),
  value = c("120", "45 %", "80", "61 %", "200", "51 %")
)
key_figures(figures, mesos_var = "f_uni", mesos_group = "Uni of A")
#>      Key figure University of A
#> 1       Invited             120
#> 2 Response rate            45 %
key_figures(
  figures,
  mesos_var = "f_uni",
  mesos_group = "Uni of A",
  total = TRUE
)
#>      Key figure University of A  All
#> 1       Invited             120  200
#> 2 Response rate            45 % 51 %

# A national report
key_figures(figures)
#>      Key figure  All
#> 1       Invited  200
#> 2 Response rate 51 %
```
