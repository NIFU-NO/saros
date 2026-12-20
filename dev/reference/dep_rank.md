# Rank the Questions

Rank the Questions

## Usage

``` r
dep_rank(values, dep, descend = TRUE)
```

## Arguments

- values:

  A numeric vector named by question, from
  [`dep_rank_values()`](https://nifu-no.github.io/saros/dev/reference/dep_rank_values.md).

- dep:

  The questions, in the order of the call.

- descend:

  Whether the largest value comes first.

## Value

The names of `values`, ranked. Questions with the same value keep their
order in `dep`.
