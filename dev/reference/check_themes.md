# Check the Arguments of the Theme Scores

Internal helper of
[`setup_and_validate_makeme_args()`](https://nifu-no.github.io/saros/dev/reference/setup_and_validate_makeme_args.md).
For a theme type, checks `themes` and `theme_positive` against the data,
and makes `dep` the questions of the themes, in their order.

## Usage

``` r
check_themes(args, data, call = rlang::caller_env())
```

## Arguments

- args:

  List of makeme function arguments.

- data:

  The data frame.

- call:

  The call to name in an error.

## Value

`args`, with `dep` the questions of the themes, and `themes` a data
frame of character columns `theme` and `variable` for these.
