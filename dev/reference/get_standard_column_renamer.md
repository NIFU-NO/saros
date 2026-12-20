# Get standard column renaming function

Standardized column renaming logic for table functions

## Usage

``` r
get_standard_column_renamer(
  main_question = "",
  use_header = FALSE,
  column_mappings = NULL,
  translations = NULL
)
```

## Arguments

- main_question:

  Main question for header

- use_header:

  Whether to use main question as header

- column_mappings:

  Named list of additional column mappings

- translations:

  The `translations` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  for the headings; `NULL` for its defaults

## Value

Function for renaming columns
