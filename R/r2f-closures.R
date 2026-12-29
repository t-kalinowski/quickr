# Resolve a local closure and lower direct calls in statement, expression,
# tail and assignment positions.

resolve_local_closure <- function(callable, scope) {
  if (is.symbol(callable)) {
    binding <- scope[[as.character(callable)]]
    if (inherits(binding, LocalClosure)) {
      return(binding)
    }
  } else if (is_function_call(callable)) {
    root <- scope_root(scope)
    return(as_local_closure(
      callable,
      env = environment(scope_closure(root)),
      scope = scope,
      name = scope_unique_proc(root)
    ))
  }
  NULL
}

is_function_call <- function(x) {
  is.call(x) && identical(x[[1L]], as.symbol("function"))
}

new_local_closure <- function(fun, scope, name = NULL) {
  stopifnot(
    is.function(fun),
    inherits(scope, "quickr_scope"),
    is.null(name) || is_string(name)
  )
  LocalClosure(fun = fun, name = name, definition_scope = scope)
}

as_local_closure <- function(fun_expr, env, scope, name = NULL) {
  stopifnot(is_function_call(fun_expr))
  new_local_closure(eval(fun_expr, envir = env), scope, name = name)
}

compile_direct_closure <- function(
  closure,
  call_info,
  scope,
  hoist,
  res_var,
  require_value
) {
  proc <- compile_internal_subroutine(
    closure@name,
    closure,
    formal_vars = call_info$formal_vars,
    res_var = res_var,
    allow_void_return = !require_value || hoist$defer_errors,
    optional_args = call_info$optional_args,
    defer_errors = hoist$defer_errors
  )
  proc <- scope_register_call(scope, proc)
  check_closure_argument_timing(call_info, proc)

  if (is.null(proc$res_var) && require_value) {
    # In a lazy branch the call must run before the missing-value error.
    hoist$emit(emit_closure_call(proc, call_info, scope, hoist))
    stop("local closure does not return a value", call. = FALSE)
  }
  if (!is.null(proc$res_var) && is.null(proc$res_var@mode)) {
    stop("internal error: could not infer closure return type")
  }
  proc
}

# Omission of any optional dummy requires keyword arguments, including
# the result dummy. A failed call must return before copying an output.
emit_closure_call <- function(
  proc,
  call_info,
  scope,
  hoist,
  result = NULL,
  post = NULL
) {
  present <- call_info$formal_names[call_info$args_present]
  keywords <- any(!call_info$args_present)
  args <- if (keywords) {
    map_chr(present, function(name) {
      dummy <- call_info$formal_vars[[name]]@name
      glue("{dummy} = {call_info$args_f[[name]]}")
    })
  } else {
    unname(call_info$args_f[present])
  }
  if (!is.null(result)) {
    if (keywords) {
      result <- glue("{proc$res_var@name} = {result}")
    }
    args <- c(args, result)
  }
  code <- str_flatten_lines(
    glue("call {proc$name}({str_flatten_commas(args)})"),
    quickr_error_return_if_set(scope, uses_errors = proc$uses_errors),
    post
  )
  if (!is.null(proc$error)) {
    hoist$emit(code)
    stop(proc$error)
  }
  code
}

compile_closure_call <- function(
  call_expr,
  callable,
  closure_obj,
  scope,
  ...,
  hoist,
  position
) {
  stopifnot(
    is.call(call_expr),
    inherits(closure_obj, LocalClosure),
    inherits(scope, "quickr_scope"),
    inherits(hoist, "environment"),
    position %in% c("statement", "value", "tail")
  )

  call_expr[[1L]] <- callable
  call_info <- match_closure_call_args(
    call_expr,
    closure_obj,
    scope,
    ...,
    hoist = hoist
  )
  last_expr <- last(closure_statements(closure_obj@fun))
  if (is.null(last_expr) && position == "value" && !hoist$defer_errors) {
    stop("local closure calls that return `NULL` cannot be used as values")
  }

  proc <- compile_direct_closure(
    closure_obj,
    call_info,
    scope,
    hoist,
    res_var = if (is.null(last_expr)) NULL else Variable(),
    require_value = position == "value"
  )
  res_var <- proc$res_var
  if (is.null(res_var)) {
    return(Fortran(emit_closure_call(proc, call_info, scope, hoist)))
  }

  tmp <- hoist$declare_tmp(mode = res_var@mode, dims = res_var@dims)
  call_stmt <- emit_closure_call(proc, call_info, scope, hoist, tmp@name)
  if (position != "statement") {
    hoist$emit(call_stmt)
    Fortran(tmp@name, tmp)
  } else {
    Fortran(call_stmt)
  }
}

compile_closure_call_assignment <- function(
  target_name,
  call_expr,
  closure_obj,
  scope,
  ...,
  hoist
) {
  target_var <- get0(target_name, scope)
  target_exists <- inherits(target_var, Variable)
  target_fortran_name <- if (target_exists) {
    target_var@name
  } else {
    assignment_fortran_name(target_name, scope)
  }

  if (
    is.null(last(closure_statements(closure_obj@fun))) && !hoist$defer_errors
  ) {
    stop("local closure calls that return `NULL` cannot be assigned")
  }
  call_info <- match_closure_call_args(
    call_expr,
    closure_obj,
    scope,
    ...,
    hoist = hoist
  )

  res_var <- if (target_exists) {
    out <- Variable(
      mode = target_var@mode,
      dims = target_var@dims,
      name = target_fortran_name,
      r_name = target_name
    )
    if (logical_as_int(target_var)) {
      out@logical_as_int <- TRUE
    }
    out
  } else {
    Variable(is_return = target_name %in% scope_state(scope)$return_names)
  }

  proc <- compile_direct_closure(
    closure_obj,
    call_info,
    scope,
    hoist,
    res_var,
    require_value = TRUE
  )
  if (!target_exists) {
    inferred_res_var <- proc$res_var
    target_var <- Variable(
      mode = inferred_res_var@mode,
      dims = inferred_res_var@dims,
      name = target_fortran_name,
      r_name = target_name,
      logical_as_int = logical_as_int(inferred_res_var)
    )
    scope[[target_name]] <- target_var
  }

  arg_reads_target <- any(map_lgl(call_info$args_expr, function(e) {
    any(all.vars(e, functions = FALSE) == target_name)
  }))

  res_target <- target_fortran_name
  post <- ""
  if (arg_reads_target) {
    tmp <- hoist$declare_tmp(
      mode = target_var@mode,
      dims = target_var@dims,
      logical_as_int = logical_as_int(target_var)
    )
    res_target <- tmp@name
    post <- glue("{target_fortran_name} = {res_target}")
  }

  if (target_exists) {
    target_var@modified <- TRUE
    scope[[target_name]] <- target_var
  }

  Fortran(emit_closure_call(proc, call_info, scope, hoist, res_target, post))
}
