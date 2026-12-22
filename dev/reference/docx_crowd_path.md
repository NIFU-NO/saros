# The Word Document of a Crowd

With several crowds,
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
writes a Word document for each, named after `docx_path` and the crowd
(#735).

## Usage

``` r
docx_crowd_path(path, crowd)
```

## Arguments

- path:

  The `docx_path` of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

- crowd:

  The crowd, such as `"target"`.

## Value

The path, with `_<crowd>` before the extension.
