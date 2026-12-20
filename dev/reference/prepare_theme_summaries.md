# Work Out the Theme Scores of Every Crowd

Internal helper of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
for the theme types (#660). Scores the themes for every crowd that was
filtered, hides a theme scored for too few respondents, and hides it too
for the crowds that follow that crowd: the others and the parent follow
the target, and every crowd follows those of
`hide_for_all_crowds_if_hidden_for_crowd`.

## Usage

``` r
prepare_theme_summaries(
  args,
  omitted_cols_list,
  kept_indep_cats_list,
  data,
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

- survey:

  For survey data, the design as a `tbl_svy`, whose rows are the rows of
  `data`; `NULL` otherwise.

## Value

`args`, with `theme_summaries`, a list named by crowd of the data frames
from
[`summarize_theme_data()`](https://nifu-no.github.io/saros/dev/reference/summarize_theme_data.md)
without the hidden themes.
