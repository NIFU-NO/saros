# Read the Hide Log

Reads the log that `makeme(hide_log = )` writes, the questions that the
`hide_for_crowd_if_*` rules hid when the documents were rendered, into
one table. See the section *Hide log* of
[`makeme()`](https://nifu-no.github.io/saros/dev/reference/makeme.md)
for the columns.

## Usage

``` r
read_hide_log(folder)
```

## Arguments

- folder:

  The folder of the log, as given to `hide_log`. Its CSV files are read,
  also those in subfolders.

## Value

A data frame with a row for each question and crowd that is hidden. The
columns of `hide_log_columns` come after the others, and are empty for
the rows of documents that did not set them.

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
