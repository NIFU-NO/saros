# Read whether a plot leaves out the dependent variable's label

The counterpart to
[`attach_dep_label_hidden()`](https://nifu-no.github.io/saros/dev/reference/attach_dep_label_hidden.md).
Plots that do not record it, such as those built by an older version of
saros, fall back to the state of the data: a label blanked to `""` is
unambiguous. Anything else is left to `default`, the caller's own
setting.

## Usage

``` r
dep_label_hidden(data, default = FALSE)
```

## Arguments

- data:

  The data of a plot from
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)

- default:

  Logical; returned when the plot records nothing and its labels are not
  blank

## Value

Logical scalar
