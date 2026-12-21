# Check Quarto Website Folders for Missing index.qmd

Scans a Quarto website project directory for folders that contain `.qmd`
files (directly or in subfolders) but are missing an `index.qmd` file.
Such folders often cause a malfunctioning navigation menu in the
rendered Quarto website.

Folders whose names start with `_` or `.` are excluded, as these are
typically Quarto internal or hidden directories.

## Usage

``` r
check_quarto_website_index(path = ".", quiet = FALSE)
```

## Arguments

- path:

  *Path to project root*

  `scalar<character>` // default: `"."` (`optional`)

  The root directory of the Quarto website project to check.

- quiet:

  *Suppress warnings*

  `scalar<logical>` // default: `FALSE` (`optional`)

  If `TRUE`, no cli warnings are issued. The affected paths are still
  returned invisibly.

## Value

A character vector of folder paths (relative to `path`) that contain
`.qmd` files but lack an `index.qmd`. Returned invisibly.

## Examples

``` r
# A small website project in a temporary folder
project <- tempfile("website")
dir.create(file.path(project, "reports", "2025"), recursive = TRUE)
invisible(file.create(file.path(project, c("index.qmd", "reports/2025/a.qmd"))))

# reports/ and reports/2025/ have .qmd files below them, but no index.qmd
check_quarto_website_index(project)
#> Warning: Found 2 folders with .qmd files but no index.qmd:
#> ✖ reports
#> ✖ reports/2025
#> ℹ Missing index.qmd files can cause broken navigation menus in Quarto websites.

# The same folders, returned without the warning
missing <- check_quarto_website_index(project, quiet = TRUE)
missing
#> [1] "reports"      "reports/2025"

unlink(project, recursive = TRUE)
```
