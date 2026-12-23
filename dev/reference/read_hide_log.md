# Read the Hide Log

Reads the log that `makeme(hide_log = )` writes, the questions that the
`hide_for_crowd_if_*` rules hid when the documents were rendered, into
one table, or the settings of those rules in each call. See the section
*Hide log* of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
for the columns.

## Usage

``` r
read_hide_log(folder, what = c("hidden", "settings"))
```

## Arguments

- folder:

  The folder of the log, as given to `hide_log`. Its CSV files are read,
  also those in subfolders.

- what:

  `"hidden"`, the default, for the questions that were hidden, or
  `"settings"` for the settings of the rules, such as the thresholds, in
  each call of
  [`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md).

## Value

With `what = "hidden"`, a data frame with a row for each question and
crowd that is hidden. With `what = "settings"`, a data frame with a row
for each call, or one for several calls in a chunk with the same
settings; all its columns are text. The columns of `hide_log_columns`
come after the others, and are empty for the rows of documents that did
not set them.

## Examples

``` r
log_folder <- tempfile("hide_log")
dir.create(log_folder)
read_hide_log(log_folder) # nothing logged yet
#>  [1] document    chunk       variable    label       mesos_var   mesos_group
#>  [7] crowd       rule        threshold   value      
#> <0 rows> (or 0-length row.names)
unlink(log_folder, recursive = TRUE)
```
