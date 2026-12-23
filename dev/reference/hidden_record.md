# Record of the Hidden Dependent Variables

Internal helper for `makeme(record_hidden = TRUE)` (#668). Works out,
for each crowd that was asked for, the dependent variables it does not
show, and keeps what
[`hidden_note()`](https://nifu-no.github.io/saros/dev/reference/hidden_note.md)
needs to write about them.

## Usage

``` r
hidden_record(shown, args)
```

## Arguments

- shown:

  Named list, one element per crowd identifier: the dependent variables
  the crowd shows, or `NULL` when it shows nothing.

- args:

  List of makeme function arguments.

## Value

A list with

- `crowd`: the crowd names as in the output, named by crowd identifier

- `dep`: the dependent variables asked for

- `label`: the label of each, as the output shows it, named by variable

- `hidden`: per crowd identifier, the dependent variables not shown

- `subtraction`: per crowd identifier, those of them that only
  `hide_against_subtraction` hides

- `note`, `note_some_prefix`, `note_some_suffix`, `note_subtraction`,
  `note_subtraction_some_prefix`: the texts from `translations`
