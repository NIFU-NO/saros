# The Crowds Whose Hidden Questions a Crowd Hides Too

A variable hidden for a crowd named in
`hide_for_all_crowds_if_hidden_for_crowd` is hidden for every crowd. The
others and the parent are tied to the target regardless: without the
target's result there is nothing for them to be compared with (#622,
\#658).

## Usage

``` r
linked_crowds(crwd, args, computed)
```

## Arguments

- crwd:

  The crowd.

- args:

  List of makeme function arguments.

- computed:

  The crowds filtered.

## Value

A character vector of crowds.
