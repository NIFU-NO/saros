# Rows of the Hide Log

Internal helper for `makeme(hide_log = )` (#665). For each crowd asked
for, the dependent variables it does not show, the way
[`process_crowd_data()`](https://nifu-no.github.io/saros/dev/reference/process_crowd_data.md)
works them out: those its own rules hide, those the target hides when
the crowd is the others, and those hidden for a crowd in
`hide_for_all_crowds_if_hidden_for_crowd`.

## Usage

``` r
hide_log_rows(crowd_filtering, args)
```

## Arguments

- crowd_filtering:

  The result of
  [`initialize_crowd_filtering()`](https://nifu-no.github.io/saros/dev/reference/initialize_crowd_filtering.md).

- args:

  List of makeme function arguments.

## Value

A data frame with the columns of the log except `document` and `chunk`,
and those of `hide_log_columns`. One row for each variable and crowd, in
the order of the crowds and of `dep`.
