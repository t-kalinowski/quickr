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

# A result temporary needs extents in the caller's scope. A dummy refers
# to the argument at this call, even if its name shadows another array.
# A capture can be used directly only if the same binding is visible.
# A callback has no single actual argument that can size all its results.
closure_result_dims <- function(dims, call_info, scope) {
  if (!length(dims)) {
    return(dims)
  }
  root <- scope_root(scope)
  formal_names <- map_chr(call_info$formal_vars, \(var) var@name)
  argument_dim <- function(var, axis) {
    if (!is.null(var@name) && !var@is_temporary) {
      return(storage_dimension_view(var)@dims[[axis]])
    }
    # A computed argument such as x + 1 may retain an input axis.
    source <- var@input_shape[[axis]]
    if (!is.null(source)) {
      input <- root[[source$variable]]
      return(storage_dimension_view(input)@dims[[source$axis]])
    }
    var@dims[[axis]]
  }

  caller_value <- function(dim) {
    name <- dim[[2L]]
    axis <- dim[[3L]]
    if (is.null(axis) && is_scalar_na(dim[[4L]])) {
      return(NULL)
    }
    index <- match(name, formal_names)
    if (!is.na(index)) {
      if (is.null(axis)) {
        return(r2size(call_info$args_expr[[index]], scope))
      }
      return(argument_dim(call_info$args_f[[index]]@value, axis))
    }
    host <- scope_fortran_binding(name, root)
    if (!is.null(host) && identical(host, scope_fortran_binding(name, scope))) {
      return(dim)
    }
    NULL
  }
  lookup <- function(dim) {
    value <- caller_value(dim)
    if (!is.null(dim[[3L]])) {
      return(value)
    }
    # A count computed only inside the procedure cannot size the storage
    # passed to it. An unchanged scalar dummy takes the caller's value.
    if (is.null(value) || is_scalar_na(value)) {
      stop(
        "closure result dimensions must be known to the caller",
        call. = FALSE
      )
    }
    # A one-element result still needs an array dummy.
    if (dim_is_one(value)) call("+", 0L, 1L) else value
  }
  lapply(dims, declared_dim, lookup)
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

  dims <- closure_result_dims(proc$result_dims, call_info, scope)
  # Argument reads can associate a pointer that supplies an extent.
  tmp <- hoist$declare_tmp_at_point(mode = res_var@mode, dims = dims)
  # A nested procedure may forward the stored dimensions to its caller.
  # At the outermost level the expression can supply a C output or a
  # prologue allocation, where the local array may not yet exist.
  if (identical(scope, scope_root(scope))) {
    tmp@dims <- lapply(dims, declared_dim)
  }
  call_stmt <- emit_closure_call(proc, call_info, scope, hoist, tmp@name)
  if (position != "statement") {
    hoist$emit(call_stmt)
    Fortran(tmp@name, tmp)
  } else {
    Fortran(call_stmt)
  }
}

compile_closure_call_assignment <- function(
  target,
  call_expr,
  closure_obj,
  scope,
  ...,
  hoist
) {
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

  proc <- compile_direct_closure(
    closure_obj,
    call_info,
    scope,
    hoist,
    assignment_result(target),
    require_value = TRUE
  )
  if (is.null(target@mode)) {
    target@mode <- proc$res_var@mode
    dims <- closure_result_dims(proc$result_dims, call_info, scope)
    target@dims <- if (scope_is_closure(scope)) {
      dims
    } else {
      lapply(dims, declared_dim)
    }
    target@logical_as_int <- proc$res_var@logical_as_int
  }

  inputs <- unlist(call_info$arg_bindings, recursive = FALSE, use.names = FALSE)
  out <- assignment_output(
    target,
    scope,
    hoist,
    proc,
    result_dims = closure_result_dims(proc$result_dims, call_info, scope),
    arguments = inputs
  )
  code <- emit_closure_call(proc, call_info, scope, hoist, out$name, out$post)
  finish_assignment(target, code, scope)
}
