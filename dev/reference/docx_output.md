# Return a Chart or Table of a Word Type, or Write It to a Word Document

Internal helper of the Word types of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
(#735). Without `docx_path`, it returns the object. With `docx_path`, it
adds the object to a Word document from `docx_template`, writes the
document there, and returns the object invisibly.

## Usage

``` r
docx_output(object, dots, add = NULL)
```

## Arguments

- object:

  The chart, figure or table.

- dots:

  The arguments of the
  [`make_content()`](https://nifu-no.github.io/saros/dev/reference/make_content.md)
  method.

- add:

  A function of the document and `object` that adds the object to the
  document, or `NULL` for a document without it.

## Value

`object`, invisibly when it was written.
