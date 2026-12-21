# The Columns of a Summary

The one list of the columns of the summary that `crosstable()` returns
and that the figures and tables are made from (#714). In this order:

## Usage

``` r
summary_columns()
```

## Value

A data frame with one row per column.

## Details

- `name`: the column.

- `type`: the type `crosstable()` gives it, or `NA` for a column added
  to the summary later, such as `.data_label`.

- `survey_only`: `TRUE` for `.count_respondents`, which only a summary
  of survey data has (#685), and which is not one of the columns a
  summary is sorted by.

A column that is not listed here is taken for an independent variable by
[`get_indep_col_names()`](https://nifu-no.github.io/saros/dev/reference/get_indep_col_names.md)
when the summary does not say which they are.
