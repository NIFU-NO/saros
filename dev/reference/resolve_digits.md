# Decimal Places for the Data Label

Internal helper for `makeme(digits = )` (#653). With `NULL`, the
default, a proportion gets 2 decimal places and every other data label
0: with 0, every proportion rounded to 0 or 1. A number is used as
given, with a warning when it is below 2 for a proportion.

## Usage

``` r
resolve_digits(digits, data_label, call = rlang::caller_env())
```

## Arguments

- digits:

  `NULL` or a whole number, as validated.

- data_label:

  The data label, a single string.

- call:

  The environment to attribute the warning to.

## Value

A whole number.
