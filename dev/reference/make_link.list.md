# Save data to a file and return a Markdown link

The file is automatically named by a hash of the object, removing the
need to come up with unique file names inside a Quarto report. This has
the added benefit of reducing storage needs if the objects needing
linking to are identical, and all are stored in the same folder. It also
allows the user to download multiple files without worrying about
accidentally overwriting them.

## Usage

``` r
# S3 method for class 'list'
make_link(
  data,
  ...,
  folder = NULL,
  file_prefix = NULL,
  file_suffix = ".csv",
  save_fn = utils::write.csv,
  link_prefix = "[download figure data](",
  link_suffix = ")",
  separator_list_items = ". "
)
```

## Arguments

- data:

  *Data or object*

  `<data.frame|tbl|obj>`

  Data frame if using a tabular data `save_fn`, or possibly any R
  object, if a serializing `save_fn` is provided (e.g.
  [`saveRDS()`](https://rdrr.io/r/base/readRDS.html)).

  The data of an `int_plot_html` plot from
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md),
  `p$data`, holds the answer of each respondent. For it, the statistics
  that `makeme(type = "int_table_html")` gives for the same call are
  written instead.

- ...:

  *Dynamic dots*

  \<[`dynamic-dots`](https://rlang.r-lib.org/reference/dyn-dots.html)\>

  Arguments forwarded to the corresponding functions that create the
  elements.

- folder:

  *Where to store file*

  `scalar<character>` // *default:* `NULL` (`optional`)

  `NULL` stores the file in the working directory, `"."`.

- file_prefix:

  *File prefix*

  `scalar<character>` // *default:* `NULL` (`optional`)

  Put before the hash in the file name. `NULL` puts nothing there.

- file_suffix:

  *File suffix*

  `scalar<character>` // *default:* `".csv"` (`optional`)

  Put after the hash in the file name. Include the dot before the
  extension.

- save_fn:

  *Saving function*

  `function` // *default:*
  [`utils::write.csv`](https://rdrr.io/r/utils/write.table.html)

  Can be any saving/writing function. However, first argument must be
  the object to be saved, and the second must be the path. Hence,
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
  must be wrapped in another function with `filename` and `object`
  swapped. See
  [`ggsaver()`](https://nifu-no.github.io/saros/dev/reference/ggsaver.md)
  for an example of such a wrapper function.

- link_prefix:

  *Link prefix*

  `scalar<character>` // *default:* `"[download figure data]("`
  (`optional`)

  Put before the path of the file in the link that is returned.

- link_suffix:

  *Link suffix*

  `scalar<character>` // *default:* `")"` (`optional`)

  Put after the path of the file in the link that is returned.

- separator_list_items:

  *Separator string between multiple list items*

  `scalar<character>` // *default:* `". "` (`optional`)

## Examples

``` r
# A file and a link for each element of the list
make_link(
  list(head(mtcars), tail(mtcars)),
  folder = tempdir(),
  separator_list_items = " | "
)
#> [1] "[download figure data](/tmp/Rtmpyd8Mux/eb75e4f9935506d843031d463fcb1494.csv) | [download figure data](/tmp/Rtmpyd8Mux/b5ebffb6be7b7793cbf57e5b46e7d382.csv)"
```
