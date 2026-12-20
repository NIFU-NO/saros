# The Text of the Side Columns, One Row for Each Bar and Column

The Text of the Side Columns, One Row for Each Bar and Column

## Usage

``` r
side_text_data(data, side_columns, positions, by, decimal_symbol = ".")
```

## Arguments

- data:

  The data of the figure, with the `.side_*` columns.

- side_columns:

  The `side_columns` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

- positions:

  Where the columns go, from
  [`side_layout()`](https://nifu-no.github.io/saros/dev/reference/side_layout.md).

- by:

  The columns of the axis and of the facets.

- decimal_symbol:

  The decimal symbol.

## Value

A data frame of the columns `by`, `.side_y` and `.side_label`.
