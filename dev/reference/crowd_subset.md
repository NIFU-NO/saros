# The Rows and Questions of a Crowd

Internal helper of
[`process_crowd_data()`](https://nifu-no.github.io/saros/dev/reference/process_crowd_data.md),
and of
[`choose_dep()`](https://nifu-no.github.io/saros/dev/reference/choose_dep.md),
which needs the summary of a crowd before the output is made (#661).

## Usage

``` r
crowd_subset(
  crwd,
  args,
  omitted_cols_list,
  kept_indep_cats_list,
  data,
  mesos_var,
  mesos_group,
  survey = NULL,
  quiet = FALSE
)
```

## Arguments

- crwd:

  Character string identifying the current crowd

- args:

  List of makeme function arguments

- omitted_cols_list:

  Named list of omitted variables for each crowd

- kept_indep_cats_list:

  Named list of kept independent categories for each crowd

- data:

  Data frame being analyzed

- mesos_var:

  Mesos-level grouping variable

- mesos_group:

  Specific mesos group identifier

- survey:

  For survey data, the whole design as a `tbl_svy`, whose rows are the
  rows of `data`. The crowd's rows are taken from it.

- quiet:

  Whether to leave out the warnings about a crowd without data and about
  questions without valid answers.

## Value

`NULL` when the crowd has no data or no question to show, else a list of

- `data`: the crowd's rows, with the columns of
  [`crowd_columns()`](https://nifu-no.github.io/saros/dev/reference/crowd_columns.md)
  that are not omitted questions

- `survey`: for survey data, the design of the same rows, else `NULL`

- `dep`, `indep`: the dependent and independent variables

- `crowd`: the crowd
