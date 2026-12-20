# The Values of the Side Columns of a Crowd

The Values of the Side Columns of a Crowd

## Usage

``` r
side_column_values(crowd, summary, args)
```

## Arguments

- crowd:

  A list from
  [`crowd_subset()`](https://nifu-no.github.io/saros/dev/reference/crowd_subset.md).

- summary:

  The crowd's data summary.

- args:

  List of makeme function arguments, with `side_comparisons` from
  [`prepare_side_columns()`](https://nifu-no.github.io/saros/dev/reference/prepare_side_columns.md)
  when a crowd is compared.

## Value

A data frame of `.side_key` and a column `.side_<keyword>` for each
keyword of `side_columns`, `NA` where there is no value.
