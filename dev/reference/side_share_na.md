# The Share of the Answers in `categories_treated_as_na`

The Share of the Answers in `categories_treated_as_na`

## Usage

``` r
side_share_na(crowd, questions, indep, args)
```

## Arguments

- crowd:

  A list from
  [`crowd_subset()`](https://nifu-no.github.io/saros/dev/reference/crowd_subset.md).

- questions:

  The questions shown.

- indep:

  The independent variables.

- args:

  List of makeme function arguments.

## Value

A data frame of `.side_key` and `.share`: for each question and group,
the share of those who answered (not `NA`) who chose one of the
categories, weighted for survey data.
