makeme_keep_rows <- function(
  data,
  crwd,
  mesos_var = NULL,
  mesos_group = NULL,
  mesos_parent_var = NULL,
  parent_includes_target = FALSE,
  call = rlang::caller_env()
) {
  if (crwd == "all") {
    return(TRUE)
  }
  if (
    crwd == "target" &&
      rlang::is_string(mesos_var) &&
      rlang::is_string(mesos_group)
  ) {
    return(as.character(data[[mesos_var]]) == mesos_group)
  }
  if (
    crwd == "others" &&
      rlang::is_string(mesos_var) &&
      rlang::is_string(mesos_group)
  ) {
    return(as.character(data[[mesos_var]]) != mesos_group)
  }
  # The rows of the target's parent, without the target unless it is
  # included (#658)
  if (
    crwd == "parent" &&
      rlang::is_string(mesos_var) &&
      rlang::is_string(mesos_group) &&
      rlang::is_string(mesos_parent_var)
  ) {
    parent <- target_parent(
      data,
      mesos_var = mesos_var,
      mesos_group = mesos_group,
      mesos_parent_var = mesos_parent_var,
      call = call
    )
    in_parent <- as.character(data[[mesos_parent_var]]) %in% parent
    if (isTRUE(parent_includes_target)) {
      return(in_parent)
    }
    return(in_parent & !as.character(data[[mesos_var]]) %in% mesos_group)
  }
  cli::cli_abort(
    "Invalid argument combination {.arg {c('crwd', 'mesos_var', 'mesos_group')}}: {.val {c(crwd, mesos_var, mesos_group)}}."
  )
}

# The parent unit of the target group: the one value of `mesos_parent_var`
# in the target's rows (#658)
target_parent <- function(
  data,
  mesos_var,
  mesos_group,
  mesos_parent_var,
  call = rlang::caller_env()
) {
  in_target <- as.character(data[[mesos_var]]) %in% mesos_group
  parents <- as.character(data[[mesos_parent_var]][in_target])
  parents <- unique(parents[!is.na(parents)])
  if (length(parents) == 0) {
    cli::cli_abort(
      "{.arg mesos_parent_var}: the rows of {.val {mesos_group}} have no value in {.var {mesos_parent_var}}, so it has no parent.",
      call = call
    )
  }
  if (length(parents) > 1) {
    cli::cli_abort(
      c(
        "{.val {mesos_group}} must have one parent in {.var {mesos_parent_var}}, but its rows have {length(parents)}: {.val {parents}}.",
        "i" = "A group of {.arg mesos_var} belongs to one unit of {.arg mesos_parent_var}."
      ),
      call = call
    )
  }
  parents
}
