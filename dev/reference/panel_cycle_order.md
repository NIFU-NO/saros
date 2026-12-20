# The Current Cycle in the Top Panel

The panels of a figure follow the levels of the cycle after
[`process_indep_factor_levels()`](https://nifu-no.github.io/saros/dev/reference/process_indep_factor_levels.md)
has reversed them, which puts the previous cycle on top. Reversed here
first, the current cycle is on top, as with bars.

## Usage

``` r
panel_cycle_order(summary, args)
```

## Arguments

- summary:

  A data summary.

- args:

  List of makeme function arguments.

## Value

`summary`, with the levels of the cycle reversed for the panels of a
figure.
