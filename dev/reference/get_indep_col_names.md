# Identify the independent variable column(s) of a summary

A summary from `crosstable()` records its independent variables in the
attribute `saros_indep` (#714), and these are returned while all of them
are columns of `data`. The tables rename them by their labels, and data
from elsewhere has no such record.

## Usage

``` r
get_indep_col_names(data)
```

## Arguments

- data:

  A summary, or the data of a plot built from one

## Value

Character vector of column names, empty when there is none

## Details

Otherwise an independent variable is whatever column is not one of
[`summary_columns()`](https://nifu-no.github.io/saros/dev/reference/summary_columns.md).
Two companion columns have to be left out of that by-exclusion test,
since each sits next to the column it derives from and would otherwise
pass for a second independent variable: `.value`, the `int_plot_html`
data column, and `<indep>_original`, which `add_n_to_label()` adds to
hold the labels before their `(N = ...)` suffix (#620). The `.side_*`
columns that `side_columns` adds to the data of a figure are left out as
well (#657), and so is `.x_sort_key`, which places the bars of
`cat_plot_html` (#742).
