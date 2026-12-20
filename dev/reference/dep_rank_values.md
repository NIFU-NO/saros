# The Value Each Question Is Ranked By

The Value Each Question Is Ranked By

## Usage

``` r
dep_rank_values(summary, sort_by, dep, indep = NULL, categories = NULL)
```

## Arguments

- summary:

  A data summary from
  [`summarize_cat_cat_data()`](https://nifu-no.github.io/saros/dev/reference/summarize_cat_cat_data.md),
  or `NULL`.

- sort_by:

  The `sort_dep_by` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  as checked by
  [`check_dep_lists()`](https://nifu-no.github.io/saros/dev/reference/check_dep_lists.md).

- dep:

  The questions, in the order of the call.

- indep:

  The independent variables.

- categories:

  For a share, the categories from
  [`dep_rank_categories()`](https://nifu-no.github.io/saros/dev/reference/dep_rank_categories.md).

## Value

A numeric vector named by question, for the questions in `summary`. A
share is the sum of the proportions of `categories`; it, `.mean` and
`.median` are averaged over the groups of `indep`. Otherwise as in
[`add_dep_order()`](https://nifu-no.github.io/saros/dev/reference/add_dep_order.md).
