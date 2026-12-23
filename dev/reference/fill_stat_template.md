# Fill the Tooltip of the Box Plots

Internal helper (#778). The template takes the statistics in a fixed
order, so a statistic that is hidden is found by its place, in any
language. The part of the text with it is left out: the parts are the
lines, and the texts between commas. In a part that also has statistics
that are shown, the hidden ones are a dash.

## Usage

``` r
fill_stat_template(template, stats, hidden, digits = 2)
```

## Arguments

- template:

  A template for [`sprintf()`](https://rdrr.io/r/base/sprintf.html),
  such as `int_plot_tooltip` of `translations`.

- stats:

  Data frame with a column for each statistic, in the order of the
  template. Whole-number columns take one argument, and the others the
  number of digits and the value, as `%.*f` does.

- hidden:

  Logical matrix, the rows and columns of `stats`.

- digits:

  Number of decimal places.

## Value

Character vector, one text for each row of `stats`.
