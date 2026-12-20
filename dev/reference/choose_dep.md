# Choose the Questions to Show

Internal helper of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
for `dep_first_n`, `dep_last_n` and `sort_dep_reference` (#661). Ranks
the questions that no crowd hides by the summary of the crowd that
chooses them, or by its difference from the reference, and keeps the
first and the last.

## Usage

``` r
choose_dep(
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

`args`, with `dep` the questions chosen, in the order they were ranked
in, and `dep_rank` the same, for
[`apply_dep_rank()`](https://nifu-no.github.io/saros/dev/reference/apply_dep_rank.md).
