# Write to the Hide Log

Internal helper for `makeme(hide_log = )` (#665). Adds the rows of a
call to the file of the document being rendered,
`<hide_log>/<document>.csv`, and the settings of the rules in the call
to `<hide_log>/<document>.hide-settings.csv` (#516). The first call of a
render replaces the files; the later calls add their rows to them,
without duplicates. At the console, it writes nothing.

## Usage

``` r
write_hide_log(rows, args, call = rlang::caller_env())
```

## Arguments

- rows:

  The result of
  [`hide_log_rows()`](https://nifu-no.github.io/saros/dev/reference/hide_log_rows.md).

- args:

  List of makeme function arguments.

- call:

  The environment of the call, for errors.

## Value

The path of the file, invisibly, or `NULL` when nothing was written.
