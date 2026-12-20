# The Questions Whose Previous Cycle Is Not Shown

The previous cycle of a question is shown for a crowd only when the
question is comparable and passes the hide rules in the previous cycle,
for the crowd and for the crowds it follows. The current cycle has been
checked already: a question hidden in it is not shown at all.

## Usage

``` r
cycle_dropped(crowds, args)
```

## Arguments

- crowds:

  The crowds filtered.

- args:

  List of makeme function arguments.

## Value

A list named by crowd of the questions whose previous cycle is left out.
