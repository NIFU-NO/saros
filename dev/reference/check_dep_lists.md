# Check the Arguments That Choose the Questions

Internal helper of
[`setup_and_validate_makeme_args()`](https://nifu-no.github.io/saros/dev/reference/setup_and_validate_makeme_args.md),
after the rules of `validate_makeme_options()` have passed. A
`sort_dep_by` that is not character is left to the sorting code, which
names it (#651).

## Usage

``` r
check_dep_lists(args, call = rlang::caller_env())
```

## Arguments

- args:

  List of makeme function arguments.

- call:

  The call to name in an error.

## Value

`args`, invisibly, when the arguments can be used.
