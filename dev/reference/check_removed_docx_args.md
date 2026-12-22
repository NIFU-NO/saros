# Stop at the Word Arguments Removed in saros 2.0.0

`makeme(path = , docx_return_object = )` became `docx_path` (#735).

## Usage

``` r
check_removed_docx_args(dots_names, settings_names, call = rlang::caller_env())
```

## Arguments

- dots_names:

  The names in `...` of the call of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

- settings_names:

  The names of the settings of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  from
  [`global_settings_get()`](https://nifu-no.github.io/saros/dev/reference/global_settings_get.md).

- call:

  The environment of the call, for the error.

## Value

`NULL`, invisibly, or an error.
