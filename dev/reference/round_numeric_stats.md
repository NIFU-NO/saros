# Round numeric statistics

Apply rounding to numeric statistical columns

## Usage

``` r
round_numeric_stats(data, digits, translations = NULL)
```

## Arguments

- data:

  Data frame to process

- digits:

  Number of decimal places

- translations:

  The `translations` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  whose headings name the columns to round; `NULL` for its defaults

## Value

Data frame with rounded numeric columns
