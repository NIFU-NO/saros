# Get Global Options for saros-functions

Get Global Options for saros-functions

## Usage

``` r
global_settings_set(
  new,
  fn_name = "makeme",
  quiet = FALSE,
  null_deletes = FALSE
)
```

## Arguments

- new:

  List of arguments (see `?make_link()`, `?makeme()`,
  [`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md))

- fn_name:

  String, the name of the function whose settings to get, set or reset.
  One of `"makeme"`, `"make_link"`, `"n_range"`,
  `"fig_height_h_barchart"`, `"girafe"`, `"ggsaver"`,
  `"get_fig_title_suffix_from_ggplot"`, `"txt_from_cat_mesos_plots"`,
  `"insert_text"` and `"crowd_tables_as_tabset"`. `"n_range"` and
  `"n_rng"` are two names for the same settings, which
  [`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
  and
  [`n_range2()`](https://nifu-no.github.io/saros/dev/reference/n_range2.md)
  read. Any other name is an error.

- quiet:

  Flag. If `FALSE` (default), informs about what has been set.

- null_deletes:

  Flag. If `FALSE` (default), `NULL` elements in `new` become `NULL`
  elements in the option. Otherwise, the corresponding element, if
  present, is deleted from the option.

## Value

Invisibly returned list of old and new values.

## Details

`new` is laid over the settings stored for `fn_name`. When none are
stored, as after `options(saros = NULL)`, it is laid over the package
defaults, which
[`global_settings_reset()`](https://nifu-no.github.io/saros/dev/reference/global_settings_reset.md)
restores.

## Examples

``` r
global_settings_set(new = list(digits = 2))
#> `options('saros')$makeme_defaults` has now been set.
global_settings_get()$digits
#> [1] 2

# Back to the defaults
global_settings_reset()
#> `options('saros')$makeme_defaults` has now been reset to package defaults.
```
