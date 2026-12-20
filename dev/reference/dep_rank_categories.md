# The Categories of a Share

The Categories of a Share

## Usage

``` r
dep_rank_categories(summaries, sort_by)
```

## Arguments

- summaries:

  A list of data summaries from
  [`summarize_cat_cat_data()`](https://nifu-no.github.io/saros/dev/reference/summarize_cat_cat_data.md),
  or `NULL`s.

- sort_by:

  The `sort_dep_by` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

## Value

The categories whose share `sort_by` measures, taken from the categories
present in any of the summaries, or `NULL` when `sort_by` is not a
share.
