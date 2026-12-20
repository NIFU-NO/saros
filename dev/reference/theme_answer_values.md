# The Value of Each Answer to a Question of a Theme

The Value of Each Answer to a Question of a Theme

## Usage

``` r
theme_answer_values(
  x,
  score = "mean",
  positive = NULL,
  categories_treated_as_na = NULL
)
```

## Arguments

- x:

  The answers to one question.

- score:

  `"mean"` or `"share"`.

- positive:

  For `"share"`, the positive categories.

- categories_treated_as_na:

  Categories that are not valid answers.

## Value

A numeric vector, `NA` for an answer that is not valid: for `"mean"`,
the level code among the valid levels of a factor, or the number; for
`"share"`, 1 for a positive category and 0 for another.
