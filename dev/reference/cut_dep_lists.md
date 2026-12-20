# Keep the First and the Last Questions

Keep the First and the Last Questions

## Usage

``` r
cut_dep_lists(ranked, first_n = NULL, last_n = NULL)
```

## Arguments

- ranked:

  The questions, ranked, from
  [`dep_rank()`](https://nifu-no.github.io/saros/dev/reference/dep_rank.md).

- first_n, last_n:

  The `dep_first_n` and `dep_last_n` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

## Value

The first `first_n` and the last `last_n` of `ranked`, in their order;
all of `ranked` when both are `NULL`. The first take at most the first
half of `ranked`, rounded up, and the last at most the rest, so that two
calls, one for each, never show the same question.
