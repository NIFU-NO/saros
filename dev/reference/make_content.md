# Method for Creating Saros Contents

Takes the same arguments as `makeme`, except that dep and indep in
make_content are character vectors, for ease of user-customized function
programming.

## Usage

``` r
make_content(type, ...)
```

## Arguments

- type:

  *Method name*

  `scalar<character>` with a class named by itself.

  Optional string indicating the specific method. Occasionally useful
  for error messages, etc.

- ...:

  *Dots*

  Arguments provided by `makeme`

## Value

The returned object class depends on the type. `type="*_table_html"`
always returns a `tibble`. `type="*_plot_html"` always returns a
`ggplot`. `type="*_docx"` returns an mschart object for
`"cat_plot_docx"`, a `ggplot` for `"int_plot_docx"` and a data frame for
the tables, or an empty data frame when there is nothing to show. With
`docx_path`, it is also written to a Word document there.

## Examples

``` r
# makeme() calls make_content() with `type` as its class. A method for a
# new type adds the type to makeme(). This one shows N for each question,
# from the data summary that makeme() hands it.
n_table <- function(type, ...) {
  dots <- list(...)
  unique(dots$data_summary[c(".variable_label", ".count_per_dep")])
}
# Register the method: here with .S3method(), in a package with
# S3method(make_content, n_table_html) in its NAMESPACE
.S3method("make_content", "n_table_html", n_table)
"n_table_html" %in% get_makeme_types()
#> [1] TRUE
makeme(data = ex_survey, dep = b_1:b_3, type = "n_table_html")
#>   .variable_label .count_per_dep
#> 1          Bejing            300
#> 4        Brussels            300
#> 7        Budapest            300
```
