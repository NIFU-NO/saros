# Attach the Record of Hidden Variables

Attach the Record of Hidden Variables

## Usage

``` r
add_hidden_record(x, record)
```

## Arguments

- x:

  A result of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

- record:

  A record from
  [`hidden_record()`](https://nifu-no.github.io/saros/dev/reference/hidden_record.md),
  or `NULL` to leave `x` as it is.

## Value

`x`, with the record as its `saros_hidden` attribute.
