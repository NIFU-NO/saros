# The Height of a Word Chart, in Inches

`makeme(plot_height = )` is in centimetres, and officer and mschart take
inches (#758). `NULL` is the height of the text area of a page of `doc`.

## Usage

``` r
docx_plot_height(plot_height, doc)
```

## Arguments

- plot_height:

  The `plot_height` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  in centimetres, or `NULL`.

- doc:

  The rdocx document the chart goes into.

## Value

The height in inches.
