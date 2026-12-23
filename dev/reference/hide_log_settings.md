# Settings of the Hide Rules for the Hide Log

Internal helper for `makeme(hide_log = )` (#516). The settings of the
hide rules in a call, whether given in the call, set with
[`global_settings_set()`](https://nifu-no.github.io/saros/dev/reference/global_settings_set.md)
or left at their defaults.

## Usage

``` r
hide_log_settings(args)
```

## Arguments

- args:

  List of makeme function arguments.

## Value

A data frame with one row: `type`, `mesos_var`, `mesos_group`, `crowd`,
a column for each of the arguments and those of `hide_log_columns`. All
are text, as a threshold can differ between variables.
