# Put the Questions of a Summary in the Order They Were Chosen In

Sets the order a sort by `sort_dep_by` would have set: `.dep_order`, the
levels of `.variable_label` and the order of the rows. Every crowd gets
the order of the crowd that chose the questions, and ordered factors are
sorted too.

## Usage

``` r
apply_dep_rank(summary, dep_rank, args)
```

## Arguments

- summary:

  A data summary from
  [`summarize_cat_cat_data()`](https://nifu-no.github.io/saros/dev/reference/summarize_cat_cat_data.md).

- dep_rank:

  The questions, in the order they were chosen in.

- args:

  List of makeme function arguments, for `labels_always_at_top` and
  `labels_always_at_bottom`.

## Value

`summary`, reordered.
