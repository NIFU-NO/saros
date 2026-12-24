# Convert List of Tables to Quarto Tabset

Creates a Quarto tabset from a named list of data frames, rendering each
as a table in its own tab. Designed to be called within a Quarto
document code chunk with `results='asis'`.

## Usage

``` r
crowd_tables_as_tabset(
  tbl_list,
  table_fn = knitr::kable,
  pagebreak = c("never", "auto", "always")
)
```

## Arguments

- tbl_list:

  A named list of data frames. Names become tab labels. A single data
  frame, which is what
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  returns for one crowd, is an error, and so is an element without a
  name. An empty data frame, which is what
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
  returns when no crowd has anything to show, prints nothing.

- table_fn:

  A function that converts a data frame to a printable table object.
  Defaults to
  [`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html). Other
  options include `gt::gt()`, `tinytable::tt`, etc. Can be set globally
  via
  `global_settings_set(new = list(table_fn = gt::gt), fn_name = "crowd_tables_as_tabset")`.

- pagebreak:

  Character. Controls page break insertion between tables:

  - `"never"` (default): Never insert page breaks

  - `"auto"`: Insert page breaks for non-HTML/non-Typst formats only

  - `"always"`: Always insert page breaks between tables

## Value

Called for its side effects (printing tabset markdown and tables).
Returns `NULL` invisibly.

## Details

This function outputs raw Quarto markdown (level-5 headings) interleaved
with printed tables. The enclosing chunk should use the Quarto `tabset`
panel layout and `results: asis`.

## See also

[`crowd_plots_as_tabset()`](https://nifu-no.github.io/saros/dev/reference/crowd_plots_as_tabset.md)
for the plot equivalent.

## Examples

``` r
if (requireNamespace("knitr", quietly = TRUE)) {
  tbls <- makeme(
    data = ex_survey,
    dep = b_1:b_3,
    type = "cat_table_html",
    crowd = c("target", "others"),
    mesos_var = "f_uni",
    mesos_group = "Uni of A"
  )
  # In a Quarto chunk this markdown becomes a tab for each crowd
  crowd_tables_as_tabset(tbls)

  # Any function that makes a printable table from a data frame
  crowd_tables_as_tabset(
    tbls,
    table_fn = function(x) knitr::kable(x, format = "simple")
  )
}
#> ##### Target
#> 
#> 
#> |How much do you like living in |Not at all (%) |A bit (%) |A lot (%) | Total (N)|
#> |:------------------------------|:--------------|:---------|:---------|---------:|
#> |Beijing                        |48             |48        |3         |        66|
#> |Brussels                       |47             |45        |8         |        66|
#> |Budapest                       |42             |48        |9         |        66|
#> ##### Others
#> 
#> 
#> |How much do you like living in |Not at all (%) |A bit (%) |A lot (%) | Total (N)|
#> |:------------------------------|:--------------|:---------|:---------|---------:|
#> |Beijing                        |41             |47        |11        |       234|
#> |Brussels                       |48             |41        |11        |       234|
#> |Budapest                       |47             |45        |7         |       234|
#> ##### Target
#> 
#> 
#> How much do you like living in   Not at all (%)   A bit (%)   A lot (%)    Total (N)
#> -------------------------------  ---------------  ----------  ----------  ----------
#> Beijing                          48               48          3                   66
#> Brussels                         47               45          8                   66
#> Budapest                         42               48          9                   66
#> ##### Others
#> 
#> 
#> How much do you like living in   Not at all (%)   A bit (%)   A lot (%)    Total (N)
#> -------------------------------  ---------------  ----------  ----------  ----------
#> Beijing                          41               47          11                 234
#> Brussels                         48               41          11                 234
#> Budapest                         47               45          7                  234
```
