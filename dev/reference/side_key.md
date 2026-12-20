# The Key That Joins the Side Columns to the Bars

The Key That Joins the Side Columns to the Bars

## Usage

``` r
side_key(data, indep = character())
```

## Arguments

- data:

  A data frame with `.variable_name` and the columns of `indep`.

- indep:

  The independent variables.

## Value

A character vector, one element for each row: the question and its
groups of `indep`. A group is named without the "(N = ...)" of
`add_n_to_indep_label`, which differs between crowds.
