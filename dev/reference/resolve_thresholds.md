# Thresholds of the Hide Rules for Each Variable

Internal helper. A `hide_for_crowd_if_*` threshold can be a whole
number, or whole numbers named by variable with at most one unnamed
value for the others (#662). A name that is not a column of `data` is an
error, so that a typing error does not switch a rule off; a column that
is not among `dep` is ignored, so that one setting with
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
can serve every call of a report. Without an unnamed value, the
variables not named get the default of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

## Usage

``` r
resolve_thresholds(args, data, call = rlang::caller_env())
```

## Arguments

- args:

  List of makeme function arguments

- data:

  Data frame being analyzed

- call:

  The call to name in an error

## Value

`args`, with an unnamed value in every named threshold
