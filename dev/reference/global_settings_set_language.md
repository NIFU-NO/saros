# Set Every Text for the Reader in One Language

Sets, with
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
the texts that saros puts in front of the reader, in every function that
has them, so that a report in another language has no English text from
saros left (#666):

## Usage

``` r
global_settings_set_language(language = c("nb", "en"), quiet = FALSE)
```

## Arguments

- language:

  *Language*

  `scalar<character>` // *default:* `"nb"`

  `"nb"` for Norwegian bokmål, `"en"` for the English defaults.

- quiet:

  *Quiet*

  `scalar<logical>` // *default:* `FALSE`

  Whether to say which settings were set.

## Value

The settings that were set, invisibly: a list with one element for each
function, named as in
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md).

## Details

- [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md):
  `translations` (crowd names, table headings, the tooltip of
  `cat_plot_html` and the text shown on click, the label and tooltip of
  `int_plot_html`, the notes of
  [`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md),
  the texts of
  [`key_figures()`](https://nifu-no.github.io/saros/dev/reference/key_figures.md)
  and
  [`index_note()`](https://nifu-no.github.io/saros/dev/reference/add_index.md),
  the name of the total group) and `data_label_decimal_symbol`.

- 

- [`txt_from_cat_mesos_plots()`](https://nifu-no.github.io/saros/dev/reference/txt_from_cat_mesos_plots.md):
  `glue_str_pos`, `glue_str_neg` and `selected_categories_last_split`.

Only these settings change; other global settings are kept.
`language = "en"` sets them back to the defaults. A text can still be
changed afterwards, with
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
or in a call.

## Examples

``` r
global_settings_set_language("nb")
#> The texts for the reader of `makeme()`, `make_link()`, and
#> `txt_from_cat_mesos_plots()` are now set to "nb".
makeme(data = ex_survey, dep = b_1:b_3, type = "cat_table_html")
#> # A tibble: 3 × 5
#>   How much do you like l…¹ `Not at all (%)` `A bit (%)` `A lot (%)` `Totalt (N)`
#>   <ord>                    <chr>            <chr>       <chr>              <int>
#> 1 Beijing                  43               48          9                    300
#> 2 Brussels                 48               42          10                   300
#> 3 Budapest                 46               46          8                    300
#> # ℹ abbreviated name: ¹​`How much do you like living in`
global_settings_set_language("en")
#> The texts for the reader of `makeme()`, `make_link()`, and
#> `txt_from_cat_mesos_plots()` are now set to "en".
```
