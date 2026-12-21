# A Summary from Its Columns

Gives `x` the columns of a summary from `crosstable()`, in their order
and followed by `indep`. A column of
[`summary_columns()`](https://nifu-no.github.io/saros/dev/reference/summary_columns.md)
that `x` lacks is added, filled with `NA` of its type, except
`.count_respondents`, which is kept only where `x` has it. Other columns
are dropped. The independent variables are recorded in the attribute
`saros_indep`.

## Usage

``` r
new_saros_summary(x, indep = character())
```

## Arguments

- x:

  A data frame.

- indep:

  Character vector of the independent variables in `x`.

## Value

A data frame.
