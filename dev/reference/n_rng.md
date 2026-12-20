# Obtain range of N for a given data set and other settings.

Obtain range of N for a given data set and other settings.

## Usage

``` r
n_rng(
  data,
  dep,
  indep = NULL,
  crowd = NULL,
  mesos_var = NULL,
  mesos_group = NULL,
  mesos_parent_var = NULL,
  parent_includes_target = FALSE,
  glue_template_1 = "{n}",
  glue_template_2 = "[{n[1]}-{n[2]}]",
  call = rlang::caller_env()
)
```

## Arguments

- data:

  Dataset

- dep, indep:

  Character vector, names of (in)dependent variables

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

- mesos_parent_var, parent_includes_target:

  The column of the parent units and whether the parent includes the
  target, for `crowd = "parent"`, as in
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

- glue_template_1, glue_template_2:

  String, for the case of a single value (1) or a range with
  minimum-maximum of values (2).

- call:

  Environment of the function to name in error messages.

## Value

Always a string.
