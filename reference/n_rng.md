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

  `NULL` (default) or a string, one of `"all"`, `"target"` or
  `"others"`: whose rows to count. `"target"` counts the rows where
  `mesos_var` equals `mesos_group`, `"others"` the rows where it does
  not, and `"all"` every row whatever `mesos_var` and `mesos_group` are.
  `NULL` means `"target"` when `mesos_group` is given and `"all"` when
  it is not. `"target"` and `"others"` need both `mesos_var` and
  `mesos_group`.

- mesos_var:

  Optional, NULL or string specifying name of variable used to split
  dataset.

- mesos_group:

  Optional, NULL or string specifying value in `mesos_var` indicating
  the target group.

- glue_template_1, glue_template_2:

  String, for the case of a single value (1) or a range with
  minimum-maximum of values (2).

- call:

  Environment of the function to name in error messages.

## Value

Always a string.
