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
#> # A tibble: 3 × 5
#>   `How much do you like living in` `Not at all` `A bit` `A lot` `Total (N)`
#>   <ord>                            <chr>        <chr>   <chr>         <int>
#> 1 Beijing                          129          143     28              300
#> 2 Brussels                         144          126     30              300
#> 3 Budapest                         139          138     23              300
```
