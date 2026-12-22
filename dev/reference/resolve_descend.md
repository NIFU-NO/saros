# The Direction of the Questions

Internal helper for `makeme(descend = )` (#740). With `NULL`, the
default, the questions sorted by `".variable_position"`,
`".variable_label"` or `".variable_name"` come in the order of the data
or from A to Z, and those sorted by a value, such as `".top"` or the sum
of categories, come largest first. Until \#740 the default was `TRUE`
for every sort, which put the last question first.

## Usage

``` r
resolve_descend(descend, sort_dep_by)
```

## Arguments

- descend:

  `NULL`, `TRUE` or `FALSE`, as validated.

- sort_dep_by:

  The sort of the questions, set by now.

## Value

`TRUE` or `FALSE`.
