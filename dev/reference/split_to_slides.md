# Divide a figure over slides

Only a chart with horizontal bars, boxes or violins is divided: one with
a discrete x-axis and
[`ggplot2::coord_flip()`](https://ggplot2.tidyverse.org/reference/coord_flip.html),
as [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
makes, without facets or with facets in rows. A figure that
[`fig_height_h_barchart()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart.md)
gave less than the height of a slide fits it and is not divided.

## Usage

``` r
split_to_slides(p)
```

## Arguments

- p:

  A ggplot2 object.

## Value

`p`, or an object of class `saros_slide_pages`, a list with a ggplot2
object for each slide, when `p` needs more than one.
