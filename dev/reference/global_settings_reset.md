# Reset Global Options for saros-functions

Reset Global Options for saros-functions

## Usage

``` r
global_settings_reset(fn_name = "makeme", quiet = FALSE)
```

## Arguments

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

## Value

Invisibly returned list of old and new values.

## Examples

``` r
global_settings_reset()
#> `options('saros')$makeme_defaults` has now been reset to package defaults.
```
