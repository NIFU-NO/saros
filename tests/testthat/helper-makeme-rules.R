# Shared by the tests of #641 and #651.

# The names of the rules, read from the `arg_params <- list(...)` assignment
rule_names <- function() {
  found <- NULL
  walk <- function(expr) {
    if (!is.call(expr)) {
      return(invisible())
    }
    if (
      identical(expr[[1]], as.name("<-")) &&
        identical(expr[[2]], as.name("arg_params"))
    ) {
      found <<- setdiff(names(expr[[3]]), "")
    }
    for (part in as.list(expr)[-1]) {
      if (is.call(part)) walk(part)
    }
  }
  walk(body(validate_makeme_options))
  found
}
