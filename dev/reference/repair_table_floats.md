# Repair the Tables in the XML of a Word Document

Internal helper for
[`quarto_docx_post_render()`](https://nifu-no.github.io/saros/dev/reference/quarto_docx_post_render.md)
(#362). Quarto writes a table with a label as a table with one cell and
a fixed layout, in the style "Table", which holds the caption and the
table itself.

## Usage

``` r
repair_table_floats(xml)
```

## Arguments

- xml:

  The document, from
  [`xml2::read_xml()`](http://xml2.r-lib.org/reference/read_xml.md).
  Changed in place.

## Value

The number of changes, 0 when there was nothing to repair.
