# Get Valid Data Labels for Figures and Tables

Get Valid Data Labels for Figures and Tables

## Usage

``` r
get_data_label_opts()
```

## Value

Character vector

## Examples

``` r
get_data_label_opts()
#> [1] "proportion"      "percentage"      "percentage_bare" "count"          
#> [5] "mean"            "median"         

# Each is a value of `data_label` in makeme()
makeme(
  data = ex_survey,
  dep = b_1:b_3,
  type = "cat_table_html",
  data_label = "count"
)
#> # A tibble: 3 × 6
#>   .variable_label `Not at all` `A bit` `A lot` `NA`  `Total (N)`
#>   <ord>           <chr>        <chr>   <chr>   <chr>       <int>
#> 1 Budapest        139          138     23      ""            300
#> 2 Brussels        144          126     30      ""            300
#> 3 Bejing          129          143     28      ""            300
```
