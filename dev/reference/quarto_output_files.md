# Output Files of a Quarto Render

Internal helper for the post-render functions. Returns the paths, or
those Quarto writes to stdin when there are none.

## Usage

``` r
quarto_output_files(output_files, fn)
```

## Arguments

- output_files:

  Character vector of paths, possibly empty.

- fn:

  Name of the function that asks, for the message.

## Value

Character vector of paths, empty when none are found.
