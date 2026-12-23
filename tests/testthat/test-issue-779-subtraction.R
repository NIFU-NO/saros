# #779: a question hidden in the report of one group must not be possible to
# work out from the reports of the other groups.

# Groups of the sizes given, named, with a question with two answers in each
groups_of <- function(sizes, parents = NULL) {
  data <- data.frame(g = rep(names(sizes), sizes))
  data$q1 <- factor(rep_len(c("yes", "no"), nrow(data)))
  data$q2 <- factor(rep_len(c("no", "yes", "yes"), nrow(data)))
  if (!is.null(parents)) {
    data$p <- unname(parents[data$g])
  }
  for (col in names(data)) attr(data[[col]], "label") <- col
  data
}

report_of <- function(group, data, ..., dep = "q1", limit = 10, crowd = c("target", "others", "all")) {
  makeme(
    data = data,
    dep = tidyselect::all_of(dep),
    type = "cat_table_html",
    crowd = crowd,
    mesos_var = "g",
    mesos_group = group,
    hide_for_crowd_if_valid_n_below = limit,
    record_hidden = TRUE,
    ...
  )
}

# The crowds that the report of each group shows for a question
shown_in <- function(data, ..., dep = "q1") {
  groups <- sort(unique(data$g[!is.na(data$g)]))
  lapply(rlang::set_names(groups), function(group) {
    record <- attr(report_of(group, data, ..., dep = dep), "saros_hidden")
    names(record$hidden)[!vapply(record$hidden, function(x) dep[1] %in% x, logical(1))]
  })
}

shows_target <- function(...) {
  shown <- shown_in(...)
  names(shown)[vapply(shown, function(x) "target" %in% x, logical(1))]
}

sizes <- c(a = 4, b = 46, c = 57, d = 30, e = 60)

testthat::test_that("nothing more is hidden by default (#779)", {
  data <- groups_of(sizes)
  testthat::expect_equal(shows_target(data), c("b", "c", "d", "e"))
  testthat::expect_equal(shown_in(data)$c, c("target", "others", "all"))
})

testthat::test_that("\"next_group\" hides the smallest group still shown (#779)", {
  data <- groups_of(sizes)
  shown <- shown_in(data, hide_against_subtraction = "next_group")
  testthat::expect_equal(shown$a, "all")
  testthat::expect_equal(shown$d, "all")
  for (group in c("b", "c", "e")) {
    testthat::expect_equal(shown[[group]], c("target", "others", "all"), info = group)
  }

  # Enough together, or nothing hidden: no more is hidden
  testthat::expect_equal(
    shows_target(groups_of(c(a = 5, b = 6, c = 20, d = 30)), hide_against_subtraction = "next_group"),
    c("c", "d")
  )
  testthat::expect_equal(
    shows_target(groups_of(c(a = 15, c = 20)), hide_against_subtraction = "next_group"),
    c("a", "c")
  )
  # Too few together
  testthat::expect_equal(
    shows_target(groups_of(c(a = 4, b = 5, c = 20, d = 30)), hide_against_subtraction = "next_group"),
    "d"
  )
  # The order of the rows does not decide between groups of the same size
  data <- groups_of(c(a = 4, b = 20, c = 20, d = 30))
  reversed <- data[rev(seq_len(nrow(data))), ]
  for (col in names(data)) attr(reversed[[col]], "label") <- col
  for (x in list(data, reversed)) {
    testthat::expect_equal(
      shows_target(x, hide_against_subtraction = "next_group"),
      c("c", "d")
    )
  }
})

testthat::test_that("\"comparison\" hides the others and everyone in all reports (#779)", {
  data <- groups_of(sizes)
  shown <- shown_in(data, hide_against_subtraction = "comparison")
  testthat::expect_length(shown$a, 0)
  for (group in c("b", "c", "d", "e")) {
    testthat::expect_equal(shown[[group]], "target", info = group)
  }
  # Only where it is needed
  data <- groups_of(c(a = 5, b = 6, c = 20, d = 30))
  testthat::expect_equal(
    shown_in(data, hide_against_subtraction = "comparison")$c,
    c("target", "others", "all")
  )
})

testthat::test_that("each question is judged on its own, by its valid answers (#779)", {
  data <- groups_of(sizes)
  data$q2[data$g == "a"] <- NA
  # Nobody in a answered q2: nothing to protect
  testthat::expect_equal(
    shows_target(data, dep = c("q2", "q1"), hide_against_subtraction = "next_group"),
    c("b", "c", "d", "e")
  )
  testthat::expect_equal(
    shows_target(data, dep = c("q1", "q2"), hide_against_subtraction = "next_group"),
    c("b", "c", "e")
  )
  # The size is that of the valid answers to the question
  data$q1[data$g == "e"][1:45] <- NA
  testthat::expect_equal(
    shows_target(data, hide_against_subtraction = "next_group"),
    c("b", "c", "d")
  )
  data <- groups_of(sizes)
  levels(data$q1) <- c("no", "yes", "Don't know")
  data$q1[data$g == "e"][1:45] <- "Don't know"
  testthat::expect_equal(
    shows_target(
      data,
      hide_against_subtraction = "next_group",
      categories_treated_as_na = "Don't know"
    ),
    c("b", "c", "d")
  )
})

testthat::test_that("the hidden groups together must pass every rule that protects them (#779)", {
  # Everyone in a and in b said yes: together they are 40, but still all yes
  data <- groups_of(c(a = 20, b = 20, c = 30, d = 40))
  data$q1[data$g %in% c("a", "b")] <- "yes"
  testthat::expect_equal(
    shows_target(data, hide_against_subtraction = "next_group"),
    "d"
  )
  # Hidden because few of those asked answered: nothing to protect
  data <- groups_of(c(a = 20, b = 30, c = 40))
  size <- data.frame(g = c("a", "b", "c"), size = c(100, 30, 40))
  testthat::expect_equal(
    shows_target(
      data,
      hide_against_subtraction = "next_group",
      hide_for_crowd_if_valid_prop_below = 0.5,
      hide_prop_denominator = size
    ),
    c("b", "c")
  )
})

testthat::test_that("no unsafe result can be worked out from all the reports (#779)", {
  # What the reports show, as rows of a matrix with a column for each group:
  # a sum of groups can be worked out if it is in the row space.
  can_find <- function(shown, x) {
    qr(rbind(shown, x))$rank == qr(shown)$rank
  }
  unsafe_found <- function(data, how, with_parent) {
    n <- table(data$g)
    groups <- names(n)
    unit <- diag(length(groups))
    dimnames(unit) <- list(groups, groups)
    args <- list(data, hide_against_subtraction = how)
    if (with_parent) {
      parent <- vapply(groups, function(g) data$p[data$g == g][1], character(1))
      args <- c(args, list(crowd = c("target", "others", "parent", "all"), mesos_parent_var = "p"))
    }
    shown <- do.call(shown_in, args)
    rows <- do.call(rbind, lapply(groups, function(g) {
      x <- list(target = unit[g, ], others = 1 - unit[g, ], all = rep(1, length(groups)))
      if (with_parent) x$parent <- (parent == parent[g]) - unit[g, ]
      do.call(rbind, x[shown[[g]]])
    }))
    hidden <- groups[n < 10]
    if (length(hidden) == 0 || is.null(rows)) {
      return(0)
    }
    # Every sum of groups below the limit
    sets <- unlist(
      lapply(seq_along(hidden), function(k) utils::combn(hidden, k, simplify = FALSE)),
      recursive = FALSE
    )
    sets <- Filter(function(s) sum(n[s]) < 10, sets)
    sum(vapply(sets, function(s) can_find(rows, colSums(unit[s, , drop = FALSE])), logical(1)))
  }
  withr::local_seed(779)
  found <- c(no = 0, next_group = 0, comparison = 0)
  for (i in 1:8) {
    sizes <- rlang::set_names(sample(c(2:9, 15:30), 6), letters[1:6])
    sizes[1] <- 3
    parents <- rlang::set_names(sample(c("P", "Q", "R"), 6, TRUE), letters[1:6])
    with_parent <- i > 3
    data <- groups_of(sizes, parents)
    for (how in names(found)) {
      found[[how]] <- found[[how]] + suppressWarnings(unsafe_found(data, how, with_parent))
    }
  }
  # The reports do give results away without it
  testthat::expect_gt(found[["no"]], 0)
  testthat::expect_equal(found[["next_group"]], 0)
  testthat::expect_equal(found[["comparison"]], 0)
})

testthat::test_that("the groups of a parent are protected within it (#779)", {
  safe <- function(n) function(groups) sum(n[groups]) >= 10
  n <- c(a = 4, b = 20, c = 30, d = 5, e = 6, f = 40)
  parents <- c("P", "P", "P", "Q", "Q", "Q")
  # d and e are enough together; a is not, so b of the same parent goes
  testthat::expect_equal(groups_to_hide(n, n < 10, parents, safe(n)), "b")
  # A parent with one, small group: the smallest other parent goes
  parents <- c("P", "Q", "Q", "R", "R", "R")
  testthat::expect_equal(groups_to_hide(n, n < 10, parents, safe(n)), c("b", "c"))
  # No groups left to hide
  n <- c(a = 2, b = 3)
  testthat::expect_equal(groups_to_hide(n, n < 10, NULL, safe(n)), character())
})

testthat::test_that("hidden_note() says why (#779)", {
  data <- groups_of(sizes)
  few <- "Not shown, as too few have answered or the answers vary too little."
  other <- "Not shown, as the result of a small group could be worked out from it."
  out <- report_of("d", data, hide_against_subtraction = "next_group")
  # The others follow the target, for the same reason
  testthat::expect_equal(hidden_note(out, "target"), other)
  testthat::expect_equal(hidden_note(out, "others"), other)
  testthat::expect_equal(hidden_note(out, "all"), "")
  testthat::expect_equal(
    hidden_note(report_of("a", data, hide_against_subtraction = "next_group"), "target"),
    few
  )

  # One question of each kind, and one that is shown
  data$q3 <- data$q2
  attr(data$q3, "label") <- "q3"
  data$q2[data$g == "d"][1:25] <- NA
  data$q3[data$g == "a"] <- NA
  out <- report_of("d", data, dep = c("q1", "q2", "q3"), hide_against_subtraction = "next_group")
  testthat::expect_equal(
    hidden_note(out, "target"),
    paste(
      "Not shown, as too few have answered or the answers vary too little: q2.",
      "Not shown, as the result of a small group could be worked out from them: q1."
    )
  )
  # All hidden, for both reasons
  out <- report_of("d", data, dep = c("q1", "q2"), hide_against_subtraction = "next_group")
  testthat::expect_match(hidden_note(out, "target"), "little: q2\\. Not shown, .* them: q1\\.$")
})

testthat::test_that("the hide log has the rule and the setting (#779)", {
  testthat::expect_true("hide_against_subtraction" %in% hide_log_setting_args())
  data <- groups_of(sizes)
  out <- keep_cols(
    data = data,
    dep = c("q1", "q2"),
    subtraction_vars = "q1"
  )
  testthat::expect_equal(out$hidden$rule, "hide_against_subtraction")
  testthat::expect_equal(out$kept_vars, "q2")
})

testthat::test_that("it can be set for a project, and is checked (#779)", {
  data <- groups_of(sizes)
  testthat::expect_error(
    report_of("b", data, hide_against_subtraction = "yes"),
    "hide_against_subtraction"
  )
  withr::defer(global_settings_reset(fn_name = "makeme", quiet = TRUE))
  global_settings_set(
    list(hide_against_subtraction = "next_group"),
    fn_name = "makeme",
    quiet = TRUE
  )
  testthat::expect_equal(shows_target(data), c("b", "c", "e"))
  # Without mesos_var there are no groups
  testthat::expect_equal(
    nrow(makeme(data, dep = c(q1, q2), type = "cat_table_html")),
    2
  )
})
