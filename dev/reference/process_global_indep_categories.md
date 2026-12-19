# Process Independent Categories for Global Hiding Logic

Internal helper function that applies global hiding logic to independent
variable categories based on the hide_for_all_crowds_if_hidden_for_crowd
setting.

## Usage

``` r
process_global_indep_categories(
  kept_indep_cats_list,
  hide_for_all_crowds_if_hidden_for_crowd
)
```

## Arguments

- kept_indep_cats_list:

  Named list of kept independent categories for each crowd

- hide_for_all_crowds_if_hidden_for_crowd:

  Character vector of crowd identifiers that determine global category
  exclusions. Only those that are also among the computed crowds, the
  names of `kept_indep_cats_list`, take part (#628).

## Value

Modified kept_indep_cats_list with global hiding logic applied:

- For crowds not in hide_for_all_crowds_if_hidden_for_crowd: only
  categories that were kept in the priority crowds are retained

- For priority crowds: original category lists are preserved

- When none of the named crowds was computed, every list is preserved
