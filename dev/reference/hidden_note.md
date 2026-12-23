# Note for the Reader About Hidden Questions

The `hide_for_crowd_if_*` rules of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
leave out questions that too few have answered, or whose answers vary
too little. A report then shows a caption with nothing under it, or a
figure that lacks some of its questions. `hidden_note()` gives the text
that tells the reader why.

It needs a result of `makeme(record_hidden = TRUE)`, which records the
questions not shown for each crowd.

## Usage

``` r
hidden_note(x, crowd = NULL)
```

## Arguments

- x:

  A result of `makeme(record_hidden = TRUE)`.

- crowd:

  *Which crowd to write about*

  `scalar<character>` // *default:* `NULL` (`optional`)

  A crowd that the call of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  asked for: `"target"`, `"others"` or `"all"`, or its name as in the
  output, such as `"Target"`. With `NULL`, the note is about the
  questions that no crowd of the call shows.

## Value

A string:

- `translations$hidden_note` when none of the questions is shown;

- `translations$hidden_note_some_prefix`, the labels of the questions
  not shown, and `translations$hidden_note_some_suffix`, when some are
  shown and some are not;

- `""` when every question is shown.

Questions that only `hide_against_subtraction` hides have their own
texts, `translations$hidden_note_subtraction` and
`translations$hidden_note_subtraction_some_prefix`. With questions of
both kinds, the note has a sentence for each.

The texts are those in effect for the call of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
from its `translations` or from
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md).
A label is given as the output shows it: the part after
`label_separator`. The note never states a number of answers.

## Examples

``` r
d <- ex_survey
d$b_1[d$f_uni == "Uni of A"] <- NA
out <- makeme(
  data = d, dep = b_1:b_3, type = "cat_table_html",
  crowd = c("target", "others"), mesos_var = "f_uni",
  mesos_group = "Uni of A", record_hidden = TRUE
)
names(out)
#> [1] "Target" "Others"
hidden_note(out)
#> [1] "Not shown, as too few have answered or the answers vary too little: Beijing."
hidden_note(out, crowd = "target")
#> [1] "Not shown, as too few have answered or the answers vary too little: Beijing."

# Nothing shown for the target or the others
none <- makeme(
  data = ex_survey, dep = b_1:b_3, type = "cat_table_html",
  crowd = c("target", "others"), mesos_var = "f_uni",
  mesos_group = "Uni of A", hide_for_crowd_if_valid_n_below = 1000,
  record_hidden = TRUE
)
hidden_note(none)
#> [1] "Not shown, as too few have answered or the answers vary too little."
```
