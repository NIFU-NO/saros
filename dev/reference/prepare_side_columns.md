# Work Out the Means of the Crowds of the Side Columns

Internal helper of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
for the `mean_<crowd>` keywords of `side_columns` (#657). Summarises
each crowd with its own hide rules, so that a question hidden for it has
no mean.

## Usage

``` r
prepare_side_columns(
  args,
  omitted_cols_list,
  kept_indep_cats_list,
  data,
  ...,
  survey = NULL
)
```

## Arguments

- args:

  Validated list of makeme function arguments

- omitted_cols_list:

  Named list of omitted variables for each crowd

- kept_indep_cats_list:

  Named list of kept independent categories for each crowd

- data:

  Data frame being analyzed

- ...:

  Additional arguments passed to process_crowd_data

- survey:

  For survey data, the design as a `tbl_svy`, whose rows are the rows of
  `data`; `NULL` otherwise.

## Value

`args`, with `side_comparisons`, a list named by crowd of data frames
from
[`side_means()`](https://nifu-no.github.io/saros/dev/reference/side_means.md).
