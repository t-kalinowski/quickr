# Lower one internal procedure from its formal bindings and output request.
# Registration with its caller happens after the definition is complete.

compile_internal_subroutine <- function(
  proc_name,
  closure_obj,
  formal_vars,
  res_var,
  allow_void_return = FALSE,
  forbid_superassign = character(),
  optional_args = character(),
  defer_errors = FALSE
) {
  stopifnot(
    is_string(proc_name),
    inherits(closure_obj, LocalClosure),
    is.null(res_var) || inherits(res_var, Variable)
  )
  formal_scope <- new_scope(
    closure = NULL,
    parent = closure_obj@definition_scope,
    kind = "closure_formals"
  )
  proc_scope <- new_scope(
    closure_obj@fun,
    parent = formal_scope,
    kind = "closure",
    defer_errors = defer_errors,
    forbid_superassign = forbid_superassign
  )

  stmts <- closure_statements(closure_obj@fun)
  check_optional_initialization(stmts, optional_args)
  incoming <- c(formal_vars, scope_vars(scope_root(proc_scope)))
  copies <- control_flow_locals(stmts, incoming, proc_scope)
  inits <- bind_closure_formals(
    formal_vars,
    optional_args,
    names(copies),
    formal_scope,
    proc_scope
  )
  captures <- setdiff(names(copies), names(formal_vars))
  bindings <- bind_captures(stmts, copies[captures], proc_scope)
  result <- lower_closure_body(
    bindings$stmts,
    proc_scope,
    res_var,
    allow_void_return
  )
  finalize_optional_arguments(optional_args, formal_scope, proc_scope)

  res_name <- if (!is.null(result$var)) result$var@name
  decls <- closure_declarations(
    formal_scope,
    proc_scope,
    optional_args,
    res_name
  )
  body <- str_flatten_lines(inits, bindings$inits, result$code)
  list(
    name = proc_name,
    definition = closure_definition(decls, body, bindings$targets),
    res_var = result$var,
    result_dims = result$source_dims,
    uses_errors = scope_uses_errors(proc_scope),
    host_reads = unique(scope_state(proc_scope)$host_reads),
    host_writes = unique(scope_state(proc_scope)$host_writes),
    local_bindings = decls$local_bindings,
    error = result$error
  )
}

closure_statements <- function(fun) {
  # Braces in a sequence introduce neither a binding nor a control-flow
  # boundary. Keep each statement's position for capture initialization.
  statements <- function(expr) {
    if (!is_call(expr, "{")) {
      return(list(expr))
    }
    unlist(lapply(as.list(expr)[-1L], statements), recursive = FALSE)
  }
  stmts <- statements(body(fun))
  if (!length(stmts)) {
    stop("closure body must not be empty")
  }
  stmts
}

bind_closure_formals <- function(
  formal_vars,
  optional_args,
  copied_args,
  formal_scope,
  proc_scope
) {
  formal_names <- names(formals(scope_closure(proc_scope))) %||% character()
  if (any(!nzchar(formal_names))) {
    stop("local closures must have only named arguments")
  }
  stopifnot(
    identical(names(formal_vars) %||% character(), formal_names),
    all(optional_args %in% formal_names)
  )
  # Reserve every dummy before naming the writable copies.
  for (nm in formal_names) {
    arg <- formal_vars[[nm]]
    arg@is_arg <- TRUE
    arg@r_name <- nm
    formal_scope[[nm]] <- arg
  }

  inits <- character()
  for (nm in intersect(formal_names, c(optional_args, copied_args))) {
    arg <- formal_scope[[nm]]
    optional <- nm %in% optional_args
    local_name <- make_shadow_fortran_name(proc_scope, arg@name)
    local_var <- Variable(
      mode = arg@mode,
      dims = if (optional) arg@dims else storage_dimension_view(arg)@dims,
      name = local_name,
      r_name = nm,
      logical_as_int = logical_as_int(arg)
    )
    init <- glue("{local_name} = {arg@name}")
    if (optional) {
      local_var@optional_dummy <- arg@name
      init <- glue("if (present({arg@name})) then\n  {init}\nend if")
    }
    proc_scope[[nm]] <- local_var
    inits <- c(inits, init)
  }
  inits
}

check_optional_initialization <- function(stmts, optional_args) {
  unsafe <- character()
  for (nm in optional_args) {
    used <- any(map_lgl(stmts, optional_arg_used, nm = nm))
    if (!used) {
      next
    }
    missing_init <- any(map_lgl(stmts, optional_arg_missing_init, nm = nm))
    assigned_before_use <- optional_arg_assigned_before_use(stmts, nm = nm)
    if (!missing_init && !assigned_before_use) {
      unsafe <- c(unsafe, nm)
    }
  }
  if (length(unsafe)) {
    stop(
      "optional argument(s) used without initializing when NULL: ",
      str_flatten_commas(unsafe),
      ". Add an is.null() branch that assigns a value before use.",
      call. = FALSE
    )
  }
}

lower_closure_body <- function(stmts, scope, res_var, allow_void_return) {
  if (is.null(res_var)) {
    if (is.null(last(stmts))) {
      stmts <- drop_last(stmts)
    }
    return(list(
      code = compile_statements(stmts, scope)$code,
      var = NULL,
      error = NULL
    ))
  }

  prefix <- compile_statements(drop_last(stmts), scope)
  h <- new_hoist(scope)
  expr <- prefix$error %||%
    tryCatch(
      lower_r2f_operand_in_order(
        last(stmts),
        scope,
        position = if (allow_void_return) "tail" else "value",
        hoist = h
      ),
      error = identity
    )
  if (inherits(expr, "error")) {
    if (!h$defer_errors) {
      stop(expr)
    }
    if (is.null(prefix$error)) {
      emit_quickr_error_if(".true.", conditionMessage(expr), h, scope)
      if (allow_void_return) {
        return(list(
          code = str_flatten_lines(prefix$code, h$render("")),
          var = NULL,
          error = NULL
        ))
      }
    }
    # The return is unreachable. Give the caller a typed result for the
    # signature and propagate the error after the call's earlier effects.
    if (is.null(res_var@mode)) {
      res_var@mode <- "logical"
    }
    err <- expr
    assign_code <- h$render("")
  } else if (is.null(expr@value)) {
    if (!allow_void_return) {
      stop("local closure does not return a value")
    }
    return(list(
      code = str_flatten_lines(prefix$code, h$render(expr)),
      var = NULL,
      error = NULL
    ))
  } else {
    if (is.null(expr@value@mode)) {
      stop("could not infer closure return type")
    }
    if (is.null(res_var@mode)) {
      res_var@mode <- expr@value@mode
      res_var@dims <- lapply(expr@value@dims, declared_dim)
    }
    err <- NULL
  }

  fun <- scope_closure(scope)
  used <- c(names(formals(fun)), all.vars(body(fun), functions = FALSE))
  name <- "res"
  while (name %in% used) {
    name <- paste0(name, "_")
  }
  res_var@name <- name
  # An inferred logical result written to an R output needs integer storage.
  if (res_var@is_return && identical(res_var@mode, "logical")) {
    res_var@logical_as_int <- TRUE
  }
  scope[[name]] <- res_var
  if (is.null(err)) {
    check_closure_result(expr, res_var, h, scope)
    assign_code <- h$render(glue("{name} = {expr}"))
  }
  list(
    code = str_flatten_lines(prefix$code, assign_code),
    var = res_var,
    source_dims = if (is.null(err)) expr@value@dims,
    error = err
  )
}

check_closure_result <- function(expr, res_var, hoist, proc_scope) {
  if (!identical(expr@value@mode, res_var@mode)) {
    stop(
      "closure result mode (",
      expr@value@mode,
      ") does not match output mode (",
      res_var@mode,
      ")"
    )
  }
  if (passes_as_scalar(res_var)) {
    if (!passes_as_scalar(expr@value)) {
      stop("closure must return a scalar for scalar outputs")
    }
  } else {
    if (passes_as_scalar(expr@value)) {
      stop("closure must return an array for array outputs")
    }
    if (expr@value@rank != res_var@rank) {
      stop("closure result rank does not match output rank")
    }
    for (axis in seq_len(res_var@rank)) {
      guard_conformable_dims(
        expr@value@dims[[axis]],
        res_var@dims[[axis]],
        "closure result shape does not match output shape",
        hoist,
        proc_scope,
        left = expr,
        right = res_var@name,
        left_axis = axis,
        right_axis = axis,
        checker = check_equal_dims
      )
    }
  }
}

# A supplied argument gives both the dummy and its local copy a type at
# binding time. Only an omitted argument needs a type from the body.
finalize_optional_arguments <- function(
  optional_args,
  formal_scope,
  proc_scope
) {
  for (nm in optional_args) {
    dummy <- formal_scope[[nm]]
    if (is.null(dummy@mode)) {
      local <- proc_scope[[nm]]
      if (is.null(local@mode)) {
        stop(
          "optional argument `",
          nm,
          "` type could not be inferred; provide a typed value or assign a typed default",
          call. = FALSE
        )
      }
      dummy@mode <- local@mode
      dummy@dims <- local@dims
      formal_scope[[nm]] <- dummy
    } else if (!passes_as_scalar(dummy)) {
      visible <- map_chr(scope_procedure_vars(proc_scope), \(var) var@name)
      dims <- resolve_storage_dims(dummy@dims, visible)
      symbols <- unique(unlist(lapply(dims, dimension_symbols)))
      shadowed <- symbols[vapply(
        symbols,
        function(symbol) {
          exists(symbol, proc_scope, inherits = FALSE) ||
            exists(symbol, formal_scope, inherits = FALSE) ||
            !is.null(scope_var_by_fortran_name(proc_scope, symbol)) ||
            !is.null(scope_var_by_fortran_name(formal_scope, symbol))
        },
        logical(1L)
      )]
      if (length(shadowed)) {
        # Optional arrays are copied to automatic locals before the body.
        # SIZE(optional_dummy) is not a valid specification expression;
        # supporting these shadows needs allocation inside present().
        stop(
          "optional array argument `",
          nm,
          "` has dimensions shadowed by closure bindings: ",
          str_flatten_commas(shadowed),
          call. = FALSE
        )
      }
    }
  }
}

closure_declarations <- function(
  formal_scope,
  proc_scope,
  optional_args,
  res_name
) {
  vars_formals <- scope_vars(formal_scope)
  locals <- scope_vars(proc_scope)
  if (!is.null(res_name)) {
    locals <- locals[setdiff(names(locals), res_name)]
  }

  if (length(locals)) {
    bad <- map_lgl(locals, function(v) {
      !passes_as_scalar(v) &&
        grepl(":", dims2f(v@dims, proc_scope), fixed = TRUE)
    })
    if (any(bad)) {
      stop("closures cannot declare allocatable locals yet")
    }
  }

  out_arg <- if (is.null(res_name)) {
    list()
  } else {
    setNames(list(proc_scope[[res_name]]), res_name)
  }
  # A bare argument can see a write to the host through another name.
  # Declare both sides as targets. INTENT(IN) would let a compiler reuse
  # the argument's value from before the write, including after forwarding.
  aliases <- character()
  writes <- scope_state(proc_scope)$host_writes
  for (name in names(vars_formals)) {
    binding <- vars_formals[[name]]@argument_binding
    if (is.null(binding)) {
      next
    }
    host <- possible_host_binding(binding)
    if (has_binding(writes, host)) {
      aliases[[name]] <- host$scope[[host$name]]@name
    }
  }

  dummy_args <- c(vars_formals, out_arg)
  decls <- c(
    map_chr(names(dummy_args), function(name) {
      intent <- if (identical(name, res_name)) {
        "intent(out)"
      } else if (name %in% names(aliases)) {
        "target"
      } else {
        "intent(in)"
      }
      if (name %in% optional_args) {
        intent <- paste0(intent, ", optional")
      }
      emit_decl_line(
        dummy_args[[name]],
        formal_scope,
        intent,
        shape = "assumed"
      )
    }),
    emit_local_decls(locals, proc_scope)
  )
  list(
    args = c(map_chr(vars_formals, \(var) var@name), res_name),
    vars = c(dummy_args, locals),
    targets = unname(aliases),
    code = decls,
    local_bindings = unlist(lapply(locals, \(var) var@r_name))
  )
}

closure_definition <- function(decls, body_code, targets) {
  used_iso_bindings <- iso_c_binding_symbols(
    vars = decls$vars,
    body_code = body_code,
    logical_is_c_int = logical_as_int,
    uses_rng = FALSE
  )
  use_iso <- if (length(used_iso_bindings)) {
    glue("use iso_c_binding, only: {str_flatten_commas(used_iso_bindings)}")
  } else {
    NULL
  }

  list(
    signature = str_flatten_commas(decls$args),
    targets = c(targets, decls$targets),
    body = str_flatten_lines(
      indent(str_flatten_lines(use_iso, "implicit none"), 2),
      "",
      indent(str_flatten_lines(decls$code), 2),
      "",
      indent(body_code, 2)
    )
  )
}

emit_internal_subroutine <- function(name, definition) {
  proc_code <- str_flatten_lines(
    glue("subroutine {name}({definition$signature})"),
    definition$body,
    "end subroutine"
  )
  insert_fortran_line_continuations(
    proc_code,
    preserve_attributes = FALSE
  )
}
