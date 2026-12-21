check_options <- function(
  call,
  defaults_env = global_settings_get(),
  default_values = formals(makeme),
  ignore_args = .saros.env$ignore_args,
  env = parent.frame(2)
) {
  # Where the arguments of `call` are evaluated (#697). `env`, by default the
  # frame the calling function was called from, is where the call was
  # written, so it is tried first: a variable there must win over a function
  # of the same name on the search path, which every frame can see. The
  # frames of the stack used to be tried innermost first, so this function's
  # own frame found ggplot2's `theme_set()` or base `log()` before the
  # caller's variable of that name. For a method that UseMethod() dispatched
  # to, `env` is where the generic was called, and match.call() gives the
  # expressions written there. For a method that its generic calls itself,
  # as fig_height_h_barchart2() does, `env` is the generic's frame, where the
  # `..1` that match.call() gives for its `...` can be found.
  #
  # Only when an argument cannot be evaluated in `env`, and so is not on the
  # search path either, are other frames tried. First those further out, the
  # nearest first: a wrapper that builds the call with do.call() may pass on
  # expressions that were written there. Then those between `env` and this
  # function, the innermost first, for a call put together by the function
  # that calls this one. This function's own frame is never tried: its
  # variables, such as `call`, could match by chance.
  force(env)
  stack <- sys.frames()
  own <- length(stack)
  at <- which(vapply(stack, identical, logical(1), env))
  if (length(at) > 0) {
    at <- at[1]
    outer <- rev(stack[seq_len(at - 1)])
    inner <- rev(stack[seq.int(at + 1, length.out = max(0, own - at - 1))])
  } else {
    outer <- list()
    inner <- rev(stack[-own])
  }
  envs <- c(list(env), outer, inner)

  # Create sentinel value for "not found"
  not_found <- structure(list(), class = "not_found")

  eval_arg <- function(arg) {
    for (e in envs) {
      result <- tryCatch(
        eval(arg, envir = e),
        error = function(err) not_found
      )
      if (!inherits(result, "not_found")) {
        return(result)
      }
    }
    # If we get here, evaluation failed in all environments
    arg
  }

  call <- call[!names(call) %in% ignore_args]

  call <- lapply(call, function(arg) {
    if (is.language(arg)) eval_arg(arg) else arg
  })

  # Process default values
  default_values <- default_values[!names(default_values) %in% ignore_args]
  default_values <- lapply(default_values, eval)

  # Loop over each argument in the function
  arg_names <- names(default_values)
  final_args <- list()

  for (arg_name in arg_names) {
    # Try to evaluate any unevaluated arguments again
    if (is_arg_explicit(arg_name, call) && is.language(call[[arg_name]])) {
      result <- eval_arg(call[[arg_name]])
      if (!is.language(result)) {
        call[[arg_name]] <- result
      }
    }

    final_args[[arg_name]] <-
      get_argument_value(
        arg_name = arg_name,
        call = call,
        defaults_env = defaults_env,
        formals_list = default_values
      )
  }
  final_args
}
