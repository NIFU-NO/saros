# Initialize Crowd-Based Filtering Data Structures

Internal helper function that sets up the data structures needed for
crowd-based filtering and processing of variables and categories.

## Usage

``` r
initialize_crowd_filtering(crowd, args, call = rlang::caller_env())
```

## Arguments

- crowd:

  Character vector of crowd identifiers

- args:

  List of makeme function arguments

- call:

  The call to name in an error

## Value

List with four named elements:

- `kept_cols_list`: Named list of kept column information for each crowd

- `omitted_cols_list`: Named list of omitted variables for each crowd

- `kept_indep_cats_list`: Named list of kept independent categories for
  each crowd

- `hidden_list`: Named list, for each crowd, of a data frame with the
  rule that hides each omitted variable, its threshold and the value
  observed, for the hide log (#665)

## Details

For each crowd, this function calls keep_cols() and keep_indep_cats() to
determine which variables and categories should be retained based on the
various hiding criteria (NA values, sample sizes, etc.).

When `crowd` has `"others"` but not `"target"`, the lists also have an
element for the target, which the others follow (#649). The target is
not shown for it.
