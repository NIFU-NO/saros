# Stop because an argument fails its rule

The message of \#641: what the argument must be, and what was supplied,
with the value itself when it is short enough to help. For an argument
that can also be set with
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md),
it says so, since the value may not be in the call.

## Usage

``` r
abort_invalid_arg(
  arg,
  value,
  expected,
  global = FALSE,
  call = rlang::caller_env()
)
```

## Arguments

- arg:

  Name of the argument.

- value:

  The value that failed.

- expected:

  Words that complete " must be ...".

- global:

  Whether the argument can be set with
  [`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md).

- call:

  The call to name in the error.
