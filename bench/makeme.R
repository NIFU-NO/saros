# Benchmark of makeme() (#709). Not part of the package: bench/ is in
# .Rbuildignore.
#
# Run it from the package folder. It loads the working tree with pkgload,
# so that a change can be timed before and after:
#
#   Rscript bench/makeme.R                 # 300 and 50 000 rows
#   Rscript bench/makeme.R --large         # also 500 000 rows
#   Rscript bench/makeme.R --wide          # also with 300 unused columns
#   Rscript bench/makeme.R --installed     # the installed saros instead
#   Rscript bench/makeme.R --reps=10       # runs per call (default 5)
#   Rscript bench/makeme.R --out=file.csv  # also write the results
#
# Prints the median and the fastest of the elapsed seconds per call. Times
# vary between runs by up to 40 % on a busy machine: compare runs made one
# after the other, on the same machine, with nothing else running.

args <- commandArgs(trailingOnly = TRUE)
flag <- function(name) paste0("--", name) %in% args
value <- function(name, default) {
  hit <- grep(paste0("^--", name, "="), args, value = TRUE)
  if (length(hit) == 0) default else sub(paste0("^--", name, "="), "", hit[1])
}

if (flag("installed")) {
  library(saros)
} else {
  pkgload::load_all(".", quiet = TRUE)
}
reps <- as.integer(value("reps", "5"))

# ex_survey repeated to n rows. dplyr::slice() keeps the variable labels.
survey_rows <- function(n) {
  dplyr::slice(saros::ex_survey, rep_len(seq_len(nrow(saros::ex_survey)), n))
}
# The same rows with `extra` unused numeric columns
add_columns <- function(data, extra) {
  if (extra == 0) {
    return(data)
  }
  set.seed(1)
  unused <- as.data.frame(matrix(
    stats::runif(nrow(data) * extra),
    ncol = extra,
    dimnames = list(NULL, paste0("unused_", seq_len(extra)))
  ))
  cbind(data, unused)
}

# The calls of #709
calls <- list(
  "dep = b_1:b_3" = function(data) {
    makeme(data = data, dep = b_1:b_3)
  },
  "dep = b_1:b_3, indep = x1_sex" = function(data) {
    makeme(data = data, dep = b_1:b_3, indep = x1_sex)
  },
  "  same, type = cat_table_html" = function(data) {
    makeme(data = data, dep = b_1:b_3, indep = x1_sex, type = "cat_table_html")
  },
  "crowd = target/others/all, mesos_var" = function(data) {
    makeme(
      data = data,
      dep = b_1:b_3,
      crowd = c("target", "others", "all"),
      mesos_var = "f_uni",
      mesos_group = "Uni of A"
    )
  },
  "dep = c_1:c_2, indep = x1_sex, int_table_html" = function(data) {
    makeme(data = data, dep = c_1:c_2, indep = x1_sex, type = "int_table_html")
  },
  "indep = x1_sex:x3_nationality, sigtest_table_html" = function(data) {
    makeme(
      data = data,
      dep = b_1:b_3,
      indep = x1_sex:x3_nationality,
      type = "sigtest_table_html"
    )
  }
)

sizes <- c(300, 50000, if (flag("large")) 500000)
widths <- c(0, if (flag("wide")) 300)

time_call <- function(fn, data, reps) {
  fn(data) # once first, so that loading and caching are not timed
  vapply(
    seq_len(reps),
    function(i) system.time(fn(data))[["elapsed"]],
    numeric(1)
  )
}

results <- list()
for (n in sizes) {
  base <- survey_rows(n)
  for (extra in widths) {
    data <- add_columns(base, extra)
    for (name in names(calls)) {
      secs <- time_call(calls[[name]], data, reps)
      row <- data.frame(
        call = name,
        rows = n,
        cols = ncol(data),
        median_s = round(stats::median(secs), 3),
        min_s = round(min(secs), 3)
      )
      cat(sprintf(
        "%-50s %7d rows %4d cols %7.3f s\n",
        name, n, ncol(data), row$median_s
      ))
      results[[length(results) + 1]] <- row
    }
  }
}
results <- do.call(rbind, results)

cat("\n")
cat(
  "saros", as.character(utils::packageVersion("saros")),
  "|", R.version.string,
  "|", utils::sessionInfo()$running,
  "|", reps, "runs per call\n\n"
)
print(results, row.names = FALSE)

out <- value("out", NA)
if (!is.na(out)) {
  utils::write.csv(results, out, row.names = FALSE)
}
