# The Columns of Variables in the Data of makeme()

A crowd's data holds only some of the columns of the data given to
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
(#745), and keeps their positions there in the attribute
`saros_column_positions`, for `.variable_position`. Other data has no
such attribute, and the positions are those of its own columns.

## Usage

``` r
column_positions(data, vars)
```

## Arguments

- data:

  A data frame.

- vars:

  Character vector of column names.

## Value

An integer vector of positions, `NA` for a name not found.
