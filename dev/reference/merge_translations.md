# Merge Translations

Internal helper function that fills in the entries of `translations` the
caller did not name. The layers are, from the bottom: the package
default, the global setting, the list given in the call. Each is merged
the way
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
merges, so a list in the call behaves like the same list set globally.

## Usage

``` r
merge_translations(translations, global = NULL, default = list())
```

## Arguments

- translations:

  The resolved `translations` argument: the list given in the call if
  there was one, otherwise the global setting or the default.

- global:

  The `translations` of the global settings, or `NULL`.

- default:

  The default `translations` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

## Value

`default` with the entries of `global` and then of `translations` laid
over it:

- Entries without a name cannot be looked up, and are left out

- A `NULL` entry is kept, so that the validation reports it

- A `translations` that is not a bare list is returned unchanged, also
  for the validation to report
