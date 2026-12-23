# Repair the Tables of a Word File

Internal helper for
[`quarto_docx_post_render()`](https://nifu-no.github.io/saros/dev/reference/quarto_docx_post_render.md).
Replaces the file when
[`repair_table_floats()`](https://nifu-no.github.io/saros/dev/reference/repair_table_floats.md)
changed its document.

## Usage

``` r
repair_docx_tables(path)
```

## Arguments

- path:

  Path to the `.docx` file.

## Value

`TRUE` if the file was changed, `FALSE` if not.
