# Where the Side Columns Go in a Figure

The columns are drawn to the right of the bars, on the axis of the
values, with their headings on a second axis at the top.

## Usage

``` r
side_layout(side_columns, translations, prop_family, max_value)
```

## Arguments

- side_columns:

  The `side_columns` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

- translations:

  The `translations` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

- prop_family:

  Whether the bars show proportions, from 0 to 1.

- max_value:

  The largest value of a bar, when they do not.

## Value

A list of `positions` and `headings` of the columns, the `upper` limit
of the axis, and its `breaks` and `minor_breaks`, which stay under the
bars.
