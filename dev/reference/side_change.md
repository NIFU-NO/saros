# The Change From the Previous Cycle

The Change From the Previous Cycle

## Usage

``` r
side_change(summary, args, pp = FALSE)
```

## Arguments

- summary:

  The data summary of a crowd, with both cycles.

- args:

  List of makeme function arguments.

- pp:

  Whether the change is in percentage points of the categories of
  `sort_dep_by`, instead of the change in the mean.

## Value

A data frame of `.side_key`, for the current cycle of each question, and
`.change`, `NA` where the previous cycle is not shown.
