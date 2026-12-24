# Add an Index: the Average of Related Questions

`add_index()` adds a column with the average of a set of questions for
each respondent, such as the items of an instrument. The column is
numeric and can be used as `dep` in
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
for instance with `type = "int_plot_html"`. `index_note()` gives a
sentence for the caption that says what the index is the average of, and
what its ends mean.

## Usage

``` r
add_index(
  data,
  dep,
  reverse = NULL,
  name = ".index",
  label = NULL,
  min_answered = 0.5,
  categories_treated_as_na = NULL,
  label_separator = " - "
)

index_note(data, name = ".index")
```

## Arguments

- data:

  *Your data.frame/tibble or srvyr-object*

  `obj:<data.frame>|obj:<tbl_df>|obj:<srvyr>` // Required

- dep:

  *The questions of the index*

  `<tidyselect>` // Required

  Factors with the same levels, or numbers.

- reverse:

  *Questions to turn around*

  `<tidyselect>` // *default:* `NULL` (`optional`)

  Questions among `dep` that are worded in the opposite direction. The
  lowest category then counts as the highest, and so on. Only for
  factors, as the ends of the scale of a number are not known.

- name:

  *Name of the new column*

  `scalar<character>` // *default:* `".index"` (`optional`)

- label:

  *Label of the new column*

  `scalar<character>` // *default:* `NULL` (`optional`)

  The name of the index for the reader. With `NULL`, the part before
  `label_separator` that the labels of the questions share.

- min_answered:

  *Share of the questions to answer*

  `scalar<double>` // *default:* `0.5` (`optional`)

- categories_treated_as_na:

  *Categories that are not answers*

  `vector<character>` // *default:* `NULL` (`optional`)

  With `NULL`, the setting of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  from
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md).

- label_separator:

  *Label separator*

  `scalar<character>` // *default:* `" - "` (`optional`)

## Value

`add_index()` returns `data` with the new column.

`index_note()` returns a string, such as "Average of 4 questions, from 1
(Strongly disagree) to 4 (Strongly agree).". The text is the
`translations` entry `index_note` of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
or `index_note_numbers` for questions that are numbers, as set with
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
or
[`global_settings_set_language()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set_language.md).

## Details

A respondent is scored as in the section *Theme scores* of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md):

- An answer to a factor counts as 1, 2, 3 and so on, in the order of the
  levels, and a number as itself.

- `NA` and the categories of `categories_treated_as_na`, such as "Don't
  know", are not answers, and the levels are counted without them.

- The index is the average of the questions the respondent has answered.
  It is `NA` for a respondent who has answered fewer than `min_answered`
  of them.

The questions must have the same scale. A question worded in the
opposite direction of the others must be in `reverse`, or it pulls the
average towards the middle. Whether the questions measure the same thing
is for you to judge.

## Examples

``` r
survey <- add_index(ex_survey, dep = p_1:p_4, label = "Support of the parties")
index_note(survey)
#> [1] "Average of 4 questions, from 1 (Strongly disagree) to 4 (Strongly agree)."
makeme(
  data = survey, dep = .index, indep = x1_sex,
  type = "int_plot_html", interval_label = "mean"
)


# A question worded in the opposite direction
survey <- add_index(ex_survey, dep = p_1:p_4, reverse = p_2)
```
