# Decide which crowd `n_rng()` counts

`crowd = NULL` follows `mesos_group`: the target group when one is
given, every row otherwise. A crowd that needs a group it cannot
identify is an error rather than a count of everyone, which is what made
`mesos_var` and `mesos_group` silently ineffective in
[`n_range()`](https://nifu-no.github.io/saros/dev/reference/n_range.md)
(#634).

## Usage

``` r
resolve_n_rng_crowd(
  data,
  crowd = NULL,
  mesos_var = NULL,
  mesos_group = NULL,
  mesos_parent_var = NULL,
  call = rlang::caller_env()
)
```

## Arguments

- data:

  Dataset

- crowd:

  `NULL` (default) or a string, one of `"all"`, `"target"`, `"others"`
  or `"parent"`: whose rows to count. `"target"` counts the rows where
  `mesos_var` equals `mesos_group`, `"others"` the rows where it does
  not, `"parent"` the rows of the target's parent unit as in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  and `"all"` every row whatever `mesos_var` and `mesos_group` are.
  `NULL` means `"target"` when `mesos_group` is given and `"all"` when
  it is not. `"target"`, `"others"` and `"parent"` need both `mesos_var`
  and `mesos_group`, and `"parent"` also `mesos_parent_var`.

- mesos_var:

  Optional, NULL or string specifying name of variable used to split
  dataset.

- mesos_group:

  Optional, NULL or string specifying value in `mesos_var` indicating
  the target group.

- call:

  Environment of the function to name in error messages.

## Value

String, one of `"all"`, `"target"` or `"others"`.
