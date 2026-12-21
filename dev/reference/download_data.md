# The Data a Download Holds

The data of an `int_plot_html` plot holds the answer of each respondent,
with their group of `indep`, which a download must not offer.
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
attaches the statistics of `int_table_html` for the same call to it, and
these are written instead (#715).

## Usage

``` r
download_data(data)
```

## Arguments

- data:

  What
  [`make_link()`](https://nifu-no.github.io/saros/dev/reference/make_link.md)
  was given.

## Value

`data`, or the statistics attached to it.
