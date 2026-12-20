# Score the Themes

Score the Themes

## Usage

``` r
summarize_theme_data(
  data,
  themes,
  score = "mean",
  positive = NULL,
  min_answered = 0.5,
  categories_treated_as_na = NULL,
  weights = NULL
)
```

## Arguments

- data:

  A data frame, the rows of one crowd.

- themes:

  A data frame of the columns `theme` and `variable`: the questions of
  each theme that are left for the crowd.

- score:

  `"mean"` or `"share"`.

- positive:

  For `"share"`, the `theme_positive` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

- min_answered:

  The share of a theme's questions a respondent must have answered to be
  scored.

- categories_treated_as_na:

  Categories that are not valid answers.

- weights:

  `NULL`, or a weight for each row of `data`.

## Value

A data frame with a row for each theme with questions left, in their
order: `.theme`, `.score` (a mean, or a share from 0 to 1, `NA` when no
respondent is scored), `.n` (the respondents scored) and `.n_questions`
(the questions it is scored from).
