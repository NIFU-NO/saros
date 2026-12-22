# The Columns of a Crowd's Data

The data of each crowd, which
[`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
gets as `data`, holds the columns that the arguments of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
name and no others (#745).

## Usage

``` r
crowd_columns(args, dep, indep)
```

## Arguments

- args:

  List of makeme function arguments.

- dep, indep:

  The dependent and independent variables of the crowd.

## Value

A character vector of column names.
