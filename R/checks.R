# Validation Functions ----
# All validation functions use validate_* prefix for consistency and discoverability

#' Validate boolean parameter
#' @keywords internal
validate_bool <- function(
  x,
  call = rlang::caller_env(),
  arg = rlang::caller_arg(x)
) {
  if (!(is.logical(x) && length(x) == 1 && !is.na(x))) {
    cli::cli_abort(err_msg(" logical of length 1"), call = call)
  }
}

#' Validate integerish parameter
#' @keywords internal
validate_integerish <- function(
  x,
  min = -Inf,
  max = Inf,
  null_allowed = FALSE,
  call = rlang::caller_env(),
  arg = rlang::caller_arg(x)
) {
  if (isTRUE(null_allowed) && is.null(x)) {
    return()
  }
  pos_str <- if (min == 0) " positive" else "n"
  max_str <- if (!max == Inf) {
    stringi::stri_c(ignore_null = TRUE, " (max=", max, ")")
  } else {
    ""
  }
  if (!rlang::is_integerish(x, n = 1) || x > max || x < min) {
    cli::cli_abort(
      err_msg("{pos_str} integer of length 1{max_str}"),
      call = call
    )
    c(pos_str, max_str)
  }
}

#' Validate double/numeric parameter
#'
#' @param x Value to validate
#' @param min Minimum allowed value (default -Inf)
#' @param max Maximum allowed value (default Inf)
#' @param null_allowed Whether NULL is an acceptable value (default FALSE)
#' @param call Calling environment for error messages
#' @param arg Argument name for error messages
#' @keywords internal
validate_double <- function(
  x,
  min = -Inf,
  max = Inf,
  null_allowed = FALSE,
  call = rlang::caller_env(),
  arg = rlang::caller_arg(x)
) {
  if (isTRUE(null_allowed) && is.null(x)) {
    return()
  }
  pos_str <- if (min == 0) " positive" else ""

  max_str <- if (!max == Inf) {
    stringi::stri_c(ignore_null = TRUE, " (max=", max, ")")
  } else {
    ""
  }

  min_str <- if (!min == -Inf) {
    stringi::stri_c(ignore_null = TRUE, " (min=", min, ")")
  } else {
    ""
  }

  if (!rlang::is_double(x, n = 1) || x < min || x > max) {
    cli::cli_abort(
      err_msg("{pos_str} numeric of length 1{max_str}{min_str}"),
      call = call
    )
    c(pos_str, max_str, min_str)
  }
}

#' Validate string parameter
#'
#' @param x Value to validate
#' @param null_allowed Whether NULL is an acceptable value (default FALSE)
#' @param call Calling environment for error messages
#' @param arg Argument name for error messages
#' @keywords internal
validate_string <- function(
  x,
  null_allowed = FALSE,
  call = rlang::caller_env(),
  arg = rlang::caller_arg(x)
) {
  if (isTRUE(null_allowed) && is.null(x)) {
    return()
  }
  if (!rlang::is_string(x)) {
    cli::cli_abort(err_msg(" string (character of length 1)"), call = call)
  }
}

# Backwards compatibility aliases ----
check_bool <- validate_bool
check_integerish <- validate_integerish
check_double <- validate_double
check_string <- validate_string

# Validation Rule Builders (for declarative validation) ----
#
# Each builder returns a predicate with an `expected` attribute: the words that
# complete "<argument> must be ..." when the predicate fails (#641).

# " from 0 to 72", ", 0 or larger", ", 72 or smaller" or ""
describe_rule_range <- function(min = -Inf, max = Inf) {
  if (is.finite(min) && is.finite(max)) {
    paste0(" from ", min, " to ", max)
  } else if (is.finite(min)) {
    paste0(", ", min, " or larger")
  } else if (is.finite(max)) {
    paste0(", ", max, " or smaller")
  } else {
    ""
  }
}

describe_rule_null <- function(null_allowed = FALSE) {
  if (isTRUE(null_allowed)) ", or `NULL`" else ""
}

#' Create integerish validation rule
#'
#' @param min Minimum allowed value (default -Inf)
#' @param max Maximum allowed value (default Inf)
#' @param null_allowed Whether NULL is an acceptable value (default FALSE)
#' @keywords internal
validate_integerish_rule <- function(min = -Inf, max = Inf, null_allowed = FALSE) {
  structure(
    function(x) {
      if (null_allowed && is.null(x)) return(TRUE)
      rlang::is_integerish(x, n = 1) && x >= min && x <= max
    },
    expected = paste0(
      "a whole number",
      describe_rule_range(min, max),
      describe_rule_null(null_allowed)
    )
  )
}

#' Create a validation rule for a threshold of the hide rules
#'
#' A whole number, or whole numbers named by variable with at most one
#' unnamed value, the threshold of the variables not named (#662). With
#' `share = TRUE`, shares between 0 and 1 instead of whole numbers (#663).
#'
#' @param share Whether the threshold is a share between 0 and 1.
#'
#' @keywords internal
validate_threshold_rule <- function(share = FALSE) {
  structure(
    function(x) {
      if (!is.numeric(x) || length(x) == 0 || anyNA(x)) {
        return(FALSE)
      }
      if (share && any(x < 0 | x > 1)) {
        return(FALSE)
      }
      if (!share && !rlang::is_integerish(x)) {
        return(FALSE)
      }
      nms <- names(x) %||% rep("", length(x))
      nms[is.na(nms)] <- ""
      named <- nms[nms != ""]
      sum(nms == "") <= 1 && !anyDuplicated(named)
    },
    expected = if (share) {
      paste(
        "a share between 0 and 1, or shares named by variable",
        "with at most one unnamed value for the other variables"
      )
    } else {
      paste(
        "a whole number, or whole numbers named by variable",
        "with at most one unnamed value for the other variables"
      )
    }
  )
}

#' Create double validation rule
#'
#' @param min Minimum allowed value (default -Inf)
#' @param max Maximum allowed value (default Inf)
#' @param null_allowed Whether NULL is an acceptable value (default FALSE)
#' @keywords internal
validate_double_rule <- function(min = -Inf, max = Inf, null_allowed = FALSE) {
  structure(
    function(x) {
      if (null_allowed && is.null(x)) return(TRUE)
      is.numeric(x) && length(x) == 1 && x >= min && x <= max
    },
    expected = paste0(
      "a number",
      describe_rule_range(min, max),
      describe_rule_null(null_allowed)
    )
  )
}

#' Create boolean validation rule
#'
#' @param null_allowed Whether NULL is an acceptable value (default FALSE)
#' @keywords internal
validate_bool_rule <- function(null_allowed = FALSE) {
  structure(
    function(x) {
      if (null_allowed && is.null(x)) return(TRUE)
      is.logical(x) && length(x) == 1 && !is.na(x)
    },
    expected = paste0("`TRUE` or `FALSE`", describe_rule_null(null_allowed))
  )
}

#' Create string validation rule
#'
#' @param null_allowed Whether NULL is an acceptable value (default FALSE)
#' @keywords internal
validate_string_rule <- function(null_allowed = FALSE) {
  structure(
    function(x) {
      if (null_allowed && is.null(x)) return(TRUE)
      rlang::is_string(x)
    },
    expected = paste0("a string", describe_rule_null(null_allowed))
  )
}

#' Create character vector validation rule
#'
#' @param null_allowed Whether NULL is an acceptable value (default FALSE)
#' @keywords internal
validate_character_vector_rule <- function(null_allowed = FALSE) {
  structure(
    function(x) {
      if (null_allowed && is.null(x)) return(TRUE)
      is.character(x)
    },
    expected = paste0("a character vector", describe_rule_null(null_allowed))
  )
}

# Checking One Argument ----

#' Stop because an argument fails its rule
#'
#' The message of #641: what the argument must be, and what was supplied,
#' with the value itself when it is short enough to help. For an argument
#' that can also be set with [global_settings_set()], it says so, since the
#' value may not be in the call.
#'
#' @param arg Name of the argument.
#' @param value The value that failed.
#' @param expected Words that complete "<arg> must be ...".
#' @param global Whether the argument can be set with [global_settings_set()].
#' @param call The call to name in the error.
#' @keywords internal
abort_invalid_arg <- function(
  arg,
  value,
  expected,
  global = FALSE,
  call = rlang::caller_env()
) {
  supplied <- if (
    is.atomic(value) &&
      !is.logical(value) &&
      !anyNA(value) &&
      length(value) >= 1 &&
      length(value) <= 5
  ) {
    cli::format_inline(": {.val {value}}")
  } else {
    ""
  }
  cli::cli_abort(
    c(
      "{.arg {arg}} must be {expected}.",
      "x" = "You supplied {.obj_type_friendly {value}}{supplied}.",
      if (isTRUE(global)) {
        c(
          "i" = "If it is not in the call, it was set with {.fn global_settings_set}."
        )
      }
    ),
    call = call
  )
}

#' Check one argument against a rule
#'
#' For the exported functions besides [makeme()] (#710). `rule` is a
#' predicate with an `expected` attribute, as the rule builders below make.
#'
#' @param value The value to check.
#' @param rule A predicate with an `expected` attribute.
#' @param arg Name of the argument.
#' @param global Whether the argument can be set with [global_settings_set()].
#' @param call The call to name in the error.
#' @return `NULL`, invisibly, when the value passes.
#' @keywords internal
check_arg <- function(
  value,
  rule,
  arg = rlang::caller_arg(value),
  global = FALSE,
  call = rlang::caller_env()
) {
  if (isTRUE(rule(value))) {
    return(invisible())
  }
  abort_invalid_arg(
    arg = arg,
    value = value,
    expected = attr(rule, "expected"),
    global = global,
    call = call
  )
}

#' Create a validation rule from a predicate
#'
#' @param fun A predicate.
#' @param expected Words that complete "<argument> must be ...".
#' @keywords internal
validate_rule <- function(fun, expected) {
  # A closure around `fun`: a primitive such as is.function() cannot carry
  # an attribute
  structure(function(x) fun(x), expected = expected)
}

#' Create a rule for a function
#' @keywords internal
validate_function_rule <- function() {
  validate_rule(is.function, "a function")
}

#' Create a rule for a plot from makeme()
#'
#' Any output of [makeme()]: a ggplot, an mschart, a data frame (a table,
#' or what [makeme()] returns when the hide rules leave nothing to show), an
#' rdocx, or `NULL`.
#' @keywords internal
validate_makeme_plot_rule <- function() {
  validate_rule(
    function(x) {
      is.null(x) ||
        ggplot2::is_ggplot(x) ||
        inherits(x, c("ms_chart", "rdocx")) ||
        is.data.frame(x)
    },
    "an output of `makeme()`: a plot, a table, a Word document or `NULL`"
  )
}

# Batch Validation Helper ----

#' Validate multiple parameters at once
#' 
#' @param params Named list of parameter values to validate
#' @param spec Named list of validation specifications. Each element should have:
#'   - type: one of "integerish", "double", "bool", "string"
#'   - min, max: optional for numeric types
#'   - null_allowed: optional boolean (default FALSE)
#' @param call Calling environment for error messages
#' 
#' @keywords internal
validate_params <- function(params, spec, call = rlang::caller_env()) {
  for (param_name in names(spec)) {
    if (!param_name %in% names(params)) next
    
    val <- params[[param_name]]
    rules <- spec[[param_name]]
    
    switch(rules$type,
      "integerish" = validate_integerish(
        val,
        min = rules$min %||% -Inf,
        max = rules$max %||% Inf,
        null_allowed = rules$null_allowed %||% FALSE,
        call = call,
        arg = param_name
      ),
      "bool" = validate_bool(
        val,
        call = call,
        arg = param_name
      ),
      "double" = validate_double(
        val,
        min = rules$min %||% -Inf,
        max = rules$max %||% Inf,
        null_allowed = rules$null_allowed %||% FALSE,
        call = call,
        arg = param_name
      ),
      "string" = validate_string(
        val,
        null_allowed = rules$null_allowed %||% FALSE,
        call = call,
        arg = param_name
      ),
      {
        cli::cli_abort("Unknown validation type: {rules$type}", call = call)
      }
    )
  }
  invisible(TRUE)
}

# Other validation functions ----

#' @keywords internal
validate_multiple_dep_and_one_indep <-
  function(data, dep, indep, call = rlang::caller_env()) {
    dep_call <- rlang::expr_deparse(rlang::enquo(dep))
    indep_call <- rlang::expr_deparse(rlang::enquo(indep))
    if (
      (ncol(dplyr::select(.data = data, {{ dep }})) > 1L &&
        ncol(dplyr::select(.data = data, {{ indep }})) >= 1L)
    ) {
      cli::cli_abort(
        c(
          "Multiple columns for {.arg dep} and {.arg indep} are not allowed.",
          i = "You provided dep = {dep_call} and indep = {indep_call}"
        ),
        call = call
      )
      dep_call
      indep_call
    }
  }

# Backwards compatibility alias
check_multiple_dep_and_one_indep <- validate_multiple_dep_and_one_indep

# Additional palette-specific validation functions ----

check_palette_codes <- function(
  x,
  null_allowed = TRUE,
  call = rlang::caller_env(),
  arg = rlang::caller_arg(x)
) {
  if (isTRUE(null_allowed) && is.null(x)) {
    return()
  }
  if (
    !((rlang::is_list(x) &&
      all(vapply(x, is.character, logical(1)))) ||
      (isTRUE(null_allowed) && is.null(x)))
  ) {
    cli::cli_abort(
      "{.arg {arg}} must be NULL or a list of character vectors.",
      call = call
    )
  }
}

check_priority_palette_codes <- function(
  x,
  null_allowed = TRUE,
  call = rlang::caller_env(),
  arg = rlang::caller_arg(x)
) {
  if (isTRUE(null_allowed) && is.null(x)) {
    return()
  }
  if (!(rlang::is_character(x) || (isTRUE(null_allowed) && is.null(x)))) {
    cli::cli_abort(
      "{.arg {arg}} must be a character vector (possibly named) or NULL.",
      call = call
    )
  }
}

#' Validate Palette Parameters
#'
#' Validates palette-related parameters used by `girafe()` and `ggsaver()`.
#' Ensures type safety and provides clear error messages for invalid inputs.
#'
#' @param palette_codes Optional list of named character vectors
#' @param priority_palette_codes Optional character vector
#' @param label_wrap_width Integer for legend label wrapping
#' @param ncol Optional integer for legend columns
#' @param byrow Logical for legend key arrangement
#' @param call Calling environment for error messages
#'
#' @return NULL (called for side effects - validation)
#' @keywords internal
validate_palette_params <- function(
  palette_codes = NULL,
  priority_palette_codes = NULL,
  label_wrap_width = NULL,
  ncol = NULL,
  byrow = NULL,
  call = rlang::caller_env()
) {
  if (!is.null(label_wrap_width)) {
    check_integerish(label_wrap_width, min = 1, call = call)
  }
  if (!is.null(ncol)) {
    check_integerish(ncol, min = 1, null_allowed = TRUE, call = call)
  }
  if (!is.null(byrow)) {
    check_bool(byrow, call = call)
  }
  if (!is.null(palette_codes)) {
    check_palette_codes(palette_codes, call = call)
  }
  if (!is.null(priority_palette_codes)) {
    check_priority_palette_codes(priority_palette_codes, call = call)
  }
  invisible()
}
