# Check one argument against a rule

For the exported functions besides
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
(#710). `rule` is a predicate with an `expected` attribute, as the rule
builders below make.

## Usage

``` r
check_arg(
  value,
  rule,
  arg = rlang::caller_arg(value),
  global = FALSE,
  call = rlang::caller_env()
)
```

## Arguments

- value:

  The value to check.

- rule:

  A predicate with an `expected` attribute.

- arg:

  Name of the argument.

- global:

  Whether the argument can be set with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md).

- call:

  The call to name in the error.

## Value

`NULL`, invisibly, when the value passes.
