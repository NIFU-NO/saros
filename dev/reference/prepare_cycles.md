# Prepare the Data of Two Survey Cycles

Internal helper of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
(#659). Keeps the rows of the current and the previous cycle, and makes
the cycle the independent variable: a factor with the current cycle
first, so that it is drawn on top and comes first in a table.

## Usage

``` r
prepare_cycles(
  args,
  data,
  survey,
  dep_pos,
  indep_pos,
  call = rlang::caller_env()
)
```

## Arguments

- args:

  List of makeme function arguments, from `check_options()`.

- data:

  The data frame, or the variables of a survey design.

- survey:

  The survey design, or `NULL`.

- dep_pos, indep_pos:

  The positions of `dep` and `indep` in `data`.

- call:

  The call to name in an error.

## Value

A list of `args`, `data`, `survey` and `indep_pos`.
