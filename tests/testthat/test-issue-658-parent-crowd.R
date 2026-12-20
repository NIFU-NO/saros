# #658: crowd = "parent" is the rest of the unit above the target, such as
# the other programmes of the target's institution.

# Uni of A and Uni of B are in the North, the others in the South
region_data <- function() {
  data <- ex_survey
  data$region <- ifelse(
    as.character(data$f_uni) %in% c("Uni of A", "Uni of B"),
    "North",
    "South"
  )
  data
}

uni_a <- function(data = region_data(), ...) {
  makeme(
    data = data,
    dep = b_1:b_2,
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    mesos_parent_var = "region",
    type = "cat_table_html",
    ...
  )
}

testthat::test_that("makeme() returns one output for each crowd, the parent included", {
  data <- region_data()
  out <- uni_a(data, crowd = c("target", "parent", "all"))
  testthat::expect_named(out, c("Target", "Parent", "All"))
  n_a <- sum(data$f_uni == "Uni of A")
  n_b <- sum(data$f_uni == "Uni of B")
  testthat::expect_equal(unique(out$Target[["Total (N)"]]), n_a)
  # The parent is the rest of the North: Uni of B
  testthat::expect_equal(unique(out$Parent[["Total (N)"]]), n_b)
  testthat::expect_equal(unique(out$All[["Total (N)"]]), nrow(data))

  # Or the North as a whole
  out <- uni_a(data, crowd = "parent", parent_includes_target = TRUE)
  testthat::expect_equal(unique(out[["Total (N)"]]), n_a + n_b)

  # The parent is looked up for each target
  out <- makeme(
    data = data,
    dep = b_1:b_2,
    crowd = "parent",
    mesos_var = "f_uni",
    mesos_group = "Uni of C",
    mesos_parent_var = "region",
    type = "cat_table_html"
  )
  testthat::expect_equal(
    unique(out[["Total (N)"]]),
    sum(data$region == "South" & data$f_uni != "Uni of C")
  )
})

testthat::test_that("the parent has its own label in translations", {
  out <- uni_a(
    crowd = c("target", "parent"),
    translations = list(crowd_parent = "The rest of the region")
  )
  testthat::expect_named(out, c("Target", "The rest of the region"))
  global_settings_set_language("nb", quiet = TRUE)
  withr::defer(global_settings_set_language("en", quiet = TRUE))
  out <- uni_a(crowd = c("target", "parent"))
  testthat::expect_named(out, c("Enheten", "Overordnet enhet"))
})

testthat::test_that("the parent follows the target, also when the target is not asked for", {
  data <- region_data()
  in_a <- data$f_uni == "Uni of A"
  n_a_b1 <- sum(in_a & !is.na(data$b_1))
  # b_1 is too small for the target, but not for the North as a whole
  threshold <- c(b_1 = n_a_b1 + 1, 0)
  for (crowd in list(c("target", "parent"), "parent")) {
    out <- uni_a(
      data,
      crowd = crowd,
      parent_includes_target = TRUE,
      hide_for_crowd_if_valid_n_below = threshold,
      record_hidden = TRUE
    )
    hidden <- attr(out, "saros_hidden")$hidden
    testthat::expect_equal(hidden$parent, "b_1")
  }
  # Without the rule, the parent shows b_1
  out <- uni_a(
    data,
    crowd = "parent",
    parent_includes_target = TRUE,
    record_hidden = TRUE
  )
  testthat::expect_length(attr(out, "saros_hidden")$hidden$parent, 0)

  # A target with nothing to show leaves nothing for the parent
  out <- uni_a(
    data,
    crowd = c("target", "parent"),
    hide_for_crowd_if_valid_n_below = 1000
  )
  testthat::expect_length(out, 0)
})

testthat::test_that("a group with more than one parent, or none, is an error", {
  data <- region_data()
  data$region[which(data$f_uni == "Uni of A")[1]] <- "South"
  testthat::expect_error(
    uni_a(data, crowd = "parent"),
    "must have one parent in `region`"
  )
  data <- region_data()
  data$region[data$f_uni == "Uni of A"] <- NA
  testthat::expect_error(
    uni_a(data, crowd = "parent"),
    "has no parent"
  )
  testthat::expect_error(
    makeme(
      data = region_data(),
      dep = b_1:b_2,
      crowd = "parent",
      mesos_var = "f_uni",
      mesos_group = "Uni of A"
    ),
    "mesos_parent_var"
  )
  testthat::expect_error(
    makeme(
      data = region_data(),
      dep = b_1:b_2,
      crowd = "parent",
      mesos_var = "f_uni",
      mesos_group = "Uni of A",
      mesos_parent_var = "county"
    ),
    "not found in data"
  )
  testthat::expect_error(
    makeme(data = region_data(), dep = b_1:b_2, crowd = "parent"),
    "must be specified"
  )
  testthat::expect_error(uni_a(parent_includes_target = "yes"), "parent_includes_target")
})

testthat::test_that("n_range() counts the parent", {
  data <- region_data()
  n_b <- sum(data$f_uni == "Uni of B" & !is.na(data$b_1))
  testthat::expect_equal(
    n_range(
      data = data,
      dep = b_1,
      crowd = "parent",
      mesos_var = "f_uni",
      mesos_group = "Uni of A",
      mesos_parent_var = "region"
    ),
    as.character(n_b)
  )
  testthat::expect_equal(
    n_range(
      data = data,
      dep = b_1,
      crowd = "parent",
      mesos_var = "f_uni",
      mesos_group = "Uni of A",
      mesos_parent_var = "region",
      parent_includes_target = TRUE
    ),
    as.character(sum(data$region == "North" & !is.na(data$b_1)))
  )
  testthat::expect_error(
    n_range(
      data = data,
      dep = b_1,
      crowd = "parent",
      mesos_var = "f_uni",
      mesos_group = "Uni of A"
    ),
    "mesos_parent_var"
  )
})

testthat::test_that("group sizes give the parent the sum of its groups", {
  data <- region_data()
  sizes <- data.frame(
    f_uni = c("Uni of A", "Uni of B", "Uni of C", "Uni of D", "Uni of E"),
    size = c(100, 200, 300, 400, 500)
  )
  parent_rows <- data[makeme_keep_rows(
    data,
    crwd = "parent",
    mesos_var = "f_uni",
    mesos_group = "Uni of A",
    mesos_parent_var = "region"
  ), ]
  testthat::expect_equal(
    prop_denominator(
      denominator = sizes,
      crowd_data = parent_rows,
      dep = "b_1",
      crowd = "parent",
      mesos_var = "f_uni",
      mesos_group = "Uni of A"
    ),
    200
  )
})

testthat::test_that("the hide log names the rule of the parent", {
  project <- withr::local_tempdir()
  withr::local_envvar(
    QUARTO_PROJECT_DIR = project,
    QUARTO_DOCUMENT_PATH = project,
    QUARTO_DOCUMENT_FILE = "index.qmd",
    QUARTO_EXECUTE_INFO = "render-658",
    QUARTO_PROFILE = ""
  )
  data <- region_data()
  n_a_b1 <- sum(data$f_uni == "Uni of A" & !is.na(data$b_1))
  uni_a(
    data,
    crowd = c("target", "parent"),
    parent_includes_target = TRUE,
    hide_for_crowd_if_valid_n_below = c(b_1 = n_a_b1 + 1, 0),
    hide_log = "log"
  )
  log <- read_hide_log(file.path(project, "log"))
  testthat::expect_equal(log$crowd, c("target", "parent"))
  testthat::expect_equal(
    log$rule,
    c("hide_for_crowd_if_valid_n_below", "parent_follows_target")
  )
})
