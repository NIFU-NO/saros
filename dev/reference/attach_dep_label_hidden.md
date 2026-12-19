# Record whether a plot leaves out the dependent variable's label

[`fig_height_h_barchart2()`](https://nifu-no.github.io/saros/dev/reference/fig_height_h_barchart2.md)
sizes a single-variable figure differently when the dependent variable's
label is not drawn. Only the `make_content.*()` method knows whether it
is: without an independent variable the label is blanked, but with one
the facet strip that would carry it is simply left out, which leaves no
trace in the data. The answer is therefore stored on the plot data,
where
[`attach_dep_label_prefix()`](https://nifu-no.github.io/saros/dev/reference/attach_dep_label_prefix.md)
stores the main question.

## Usage

``` r
attach_dep_label_hidden(obj, hidden)
```

## Arguments

- obj:

  A ggplot or mschart object from a `make_content.*()` method

- hidden:

  Logical; `TRUE` when the dependent variable's label is not drawn

## Value

`obj`, with a `"dep_label_hidden"` attribute on `obj$data` when that is
a data frame

## Details

It used to be inferred from the presence of a `.variable_label_original`
column, which `add_n_to_label()` also creates, so a figure whose label
was drawn could be sized as though it were not (#624).
