# Validate the Type of the Independent Variable

The tables and plots group the dependent variables by the categories of
`indep`, so `indep` must be a factor, an ordered factor or a character
vector. `sigtest_table_html` runs a test for each pair instead, and
takes other classes too: two numeric variables get Spearman's rank
correlation (#718).

## Usage

``` r
validate_indep_type(type, variable_types, dep_names, indep_names)
```

## Arguments

- type:

  Character string of the requested output type

- variable_types:

  List from
  [`detect_variable_types()`](https://nifu-no.github.io/saros/dev/reference/detect_variable_types.md).

- dep_names, indep_names:

  Character vectors of the variable names.

## Value

NULL (function used for side effects - validation errors)
