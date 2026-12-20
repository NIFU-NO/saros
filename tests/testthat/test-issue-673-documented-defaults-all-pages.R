# Regression guard for #673. #648 compared the defaults that ?makeme states
# with makeme(). The same comparison over every help page found more:
# ?make_link stated five defaults that were not its defaults, and two
# internal functions inherited descriptions from makeme() whose defaults
# differ from their own. This compares every page.

testthat::test_that("the reader takes a value in brackets that close after it", {
  testthat::expect_identical(documented_value("\"N = \")."), "\"N = \"")
  testthat::expect_identical(
    documented_value("c(\".csv\", \".png\")). Should include the dot."),
    "c(\".csv\", \".png\")"
  )
  testthat::expect_identical(documented_value("\" - \" (optional)"), "\" - \"")
})

testthat::test_that("every default that a help page states is the default of its function", {
  pages <- pages_with_defaults()
  ns <- asNamespace("saros")

  # Anti-vacuity: the pages of #648 and #673 are among them, and so are
  # enough others that a page left out would be noticed
  testthat::expect_true(all(
    c(
      "makeme", "make_link", "make_link.default", "make_link.list",
      "get_colour_set", "summarize_cat_cat_data",
      "get_fig_title_suffix_from_ggplot"
    ) %in% pages
  ))
  testthat::expect_gte(length(pages), 10L)

  checked <- 0L
  for (page in pages) {
    docs <- compare_documented_defaults(get(page, envir = ns), page)
    checked <- checked + nrow(docs)
    wrong <- docs[!docs$same, , drop = FALSE]
    testthat::expect_identical(
      nrow(wrong),
      0L,
      info = paste(
        sprintf(
          "?%s, %s: documented %s, is %s",
          page, wrong$argument, wrong$documented, wrong$actual
        ),
        collapse = "\n"
      )
    )
  }
  testthat::expect_gte(checked, 100L)
})

testthat::test_that("the defaults of #673 are the ones stated", {
  docs <- compare_documented_defaults(make_link, "make_link")
  testthat::expect_true(all(
    c("folder", "file_prefix", "file_suffix", "link_prefix", "link_suffix") %in%
      docs$argument
  ))
  testthat::expect_true(all(docs$same))

  docs <- compare_documented_defaults(get_colour_set, "get_colour_set")
  testthat::expect_true(all(
    c("colour_2nd_binary_cat", "common_data_type") %in% docs$argument
  ))
  testthat::expect_true(all(docs$same))

  docs <- compare_documented_defaults(summarize_cat_cat_data, "summarize_cat_cat_data")
  testthat::expect_true(all(c("sort_by", "sort_dep_by", "descend") %in% docs$argument))
  testthat::expect_true(all(docs$same))
})
