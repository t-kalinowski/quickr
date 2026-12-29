# Assignment-related r2f handlers and helpers

assignment_dispatch_call_target <- function(
  target,
  args,
  scope,
  ...,
  hoist,
  assign_op
) {
  if (!is.call(target)) {
    return(NULL)
  }
  target_callable <- target[[1L]]
  stopifnot(is.symbol(target_callable))
  name <- as.symbol(paste0(as.character(target_callable), assign_op))
  handler <- get_r2f_handler(name)
  handler(args, scope, ..., hoist = hoist)
}

assignment_extract_fallthrough <- function(rhs) {
  rhs_unwrapped <- rhs
  while (is_call(rhs_unwrapped, "(") && length(rhs_unwrapped) == 2L) {
    rhs_unwrapped <- rhs_unwrapped[[2L]]
  }
  if (
    (is_call(rhs_unwrapped, "<-") || is_call(rhs_unwrapped, "=")) &&
      length(rhs_unwrapped) == 3L &&
      is.symbol(rhs_unwrapped[[2L]])
  ) {
    return(list(
      target = rhs_unwrapped[[2L]],
      rhs = rhs_unwrapped[[3L]]
    ))
  }
  NULL
}

# Array RHS assignments allocate deferred locals automatically in Fortran.
# A scalar fill has only shape metadata, so allocate its requested shape
# explicitly, retaining existing storage when the extents already match.
allocate_deferred_fill <- function(target, value, hoist, scope) {
  dims <- vapply(
    value@value@dims,
    function(dim) {
      if (is_scalar_na(dim) || !dim_guard_spellable(dim, scope)) {
        stop(
          "a deferred local fill requires known result extents",
          call. = FALSE
        )
      }
      expr <- dims2f(list(dim), scope)
      if (nzchar(expr)) expr else "1"
    },
    character(1L)
  )
  mismatches <- vapply(
    seq_along(dims),
    function(axis) {
      glue("size({target@name}, {axis}, kind=c_ptrdiff_t) /= ({dims[[axis]]})")
    },
    character(1L)
  )
  condition <- paste(mismatches, collapse = " .or. ")
  hoist$emit(glue(
    "
    if (allocated({target@name})) then
      if ({condition}) deallocate({target@name})
    end if
    if (.not. allocated({target@name})) allocate({target@name}({str_flatten_commas(dims)}))
    "
  ))
}

new_assignment_target <- function(name, scope) {
  native <- assignment_fortran_name(name, scope)
  scope_reserve_fortran_name(scope, native)
  Variable(
    name = native,
    r_name = name,
    is_return = name %in% scope_state(scope)$return_names
  )
}

# Direct calls and callbacks can infer their result from the procedure body.
# The result dummy has its own name and no caller binding or alias metadata.
assignment_result <- function(target, dims = target@dims) {
  Variable(
    mode = target@mode,
    dims = dims,
    is_return = target@is_return,
    logical_as_int = logical_as_int(target)
  )
}

# A procedure's output cannot alias its inputs or host accesses. Copy the
# result back only after the call (or all callback iterations) succeeds.
assignment_output <- function(target, scope, hoist, proc, arguments = list()) {
  binding <- list(scope = scope, name = target@r_name)
  accesses <- c(proc$host_reads, proc$host_writes, arguments)
  if (!has_binding(accesses, binding)) {
    return(list(name = target@name, post = ""))
  }
  # The dimension variables may have changed since the target was allocated.
  tmp <- hoist$declare_tmp(
    mode = target@mode,
    dims = storage_dimension_view(target)@dims,
    logical_as_int = logical_as_int(target)
  )
  list(name = tmp@name, post = glue("{target@name} = {tmp@name}"))
}

finish_assignment <- function(target, code, scope) {
  scope[[target@r_name]] <- target
  record_ordinary_assignment(target, scope)
  Fortran(code)
}

register_r2f_handler(
  "<-",
  function(args, scope, ..., hoist = NULL) {
    target <- args[[1L]]
    if (
      !is.null(
        out <- assignment_dispatch_call_target(
          target,
          args,
          scope,
          ...,
          hoist = hoist,
          assign_op = "<-"
        )
      )
    ) {
      return(out)
    }

    stopifnot(is.symbol(target))
    name <- as.character(target)

    rhs <- args[[2L]]

    # Fall-through assignment: `a <- b <- expr` (or `a <- (b <- expr)`).
    # R evaluates this right-to-left and returns the assigned value, i.e.
    # `a <- (b <- expr)` is equivalent to `b <- expr; a <- b`.
    if (!is.null(fallthrough <- assignment_extract_fallthrough(rhs))) {
      inner_stmt <- r2f(
        call("<-", fallthrough$target, fallthrough$rhs),
        scope,
        ...,
        hoist = hoist
      )
      outer_stmt <- r2f(
        call("<-", target, fallthrough$target),
        scope,
        ...,
        hoist = hoist
      )
      return(Fortran(str_flatten_lines(inner_stmt, outer_stmt)))
    }

    # Local closure definition: `f <- function(i) ...`
    if (is_function_call(rhs)) {
      scope[[name]] <- as_local_closure(
        rhs,
        environment(scope_closure(scope)),
        scope = scope,
        name = name
      )
      return(Fortran(""))
    }

    closure <- if (is.call(rhs) && is.symbol(rhs[[1L]])) {
      resolve_local_closure(rhs[[1L]], scope)
    }
    # An SVD binds a set of components rather than a single variable.
    rhs_unwrapped <- unwrap_parens(rhs)
    if (is.null(closure) && is_call(rhs_unwrapped, "svd")) {
      return(compile_svd_assignment(
        name,
        rhs_unwrapped,
        scope,
        ...,
        hoist = hoist
      ))
    }

    # Resolve <- in this frame. A formal or capture in an enclosing
    # frame stays visible to the RHS until the local binding is installed.
    var <- get0(name, scope, inherits = FALSE)
    existing_binding <- inherits(var, Variable)
    if (existing_binding) {
      var@modified <- TRUE
      var@r_name <- name
    } else {
      var <- new_assignment_target(name, scope)
    }

    if (!is.null(closure)) {
      return(compile_closure_call_assignment(
        var,
        rhs,
        closure,
        scope,
        ...,
        hoist = hoist
      ))
    }
    if (is_sapply_call(rhs)) {
      parallel <- take_parallel(hoist)
      return(compile_sapply_assignment(var, rhs, scope, hoist, parallel))
    }

    lower <- if (existing_binding) lower_r2f_operand_in_order else r2f
    value <- if (dest_supported_for_call(rhs)) {
      lower(rhs, scope, ..., hoist = hoist, dest = var)
    } else {
      lower(rhs, scope, ..., hoist = hoist)
    }

    if (is.null(value@value)) {
      stop(
        "cannot assign `",
        deparse1(rhs),
        "`: expression does not produce a value",
        call. = FALSE
      )
    }
    if (is.null(var@mode)) {
      var@mode <- value@value@mode
      var@dims <- value@value@dims
    }
    if (!existing_binding) {
      var@input_shape <- value@value@input_shape
      # An integer-backed logical expression such as rev(x) retains its
      # representation. A logical read of the same input has been converted.
      var@logical_as_int <- logical_as_int(value@value) &&
        !value@logical_booleanized
      var@r <- value@r
    } else {
      check_reassignment_narrowing(name, var, value@value)
      # A length-one vector still supplies a shape for a deferred vector;
      # its scalar ABI representation does not mean scalar rebinding here.
      if (
        is_deferred_local(var) &&
          passes_as_scalar(value@value) &&
          var@rank == value@value@rank
      ) {
        value@scalar_fill <- TRUE
      }
      check_assignment_compatible(
        name,
        var,
        value,
        hoist = hoist,
        scope = scope
      )
      if (is_deferred_local(var) && value@scalar_fill) {
        # The fill can read the old array (e.g. matrix(sum(out), n, m)).
        # Evaluate that scalar before any deallocation, without an array copy.
        scalar <- hoist_unless_name(
          Fortran(as.character(value), Variable(value@value@mode)),
          hoist
        )
        value <- Fortran(as.character(scalar), value@value)
        value@scalar_fill <- TRUE
        allocate_deferred_fill(var, value, hoist, scope)
      }
    }

    if (value@writes_to_dest) {
      # A direct matrix writer owns its allocation and shape checks.
      scope[[name]] <- var
      return(Fortran(""))
    }
    finish_assignment(var, glue("{var@name} = {value}"), scope)
  }
)

# R evaluates the replacement before subscript effects. Snapshot it before
# replaying hoisted indices, including when an index mutates its binding.
# Singleton sequence replacements such as 1:1 still have array storage;
# assigning them to scalar targets remains deferred.
replacement_value_before_indices <- function(
  value,
  indices_hoist,
  hoist,
  scope
) {
  if (!indices_hoist$is_empty()) {
    dims <- lapply(value@value@dims, function(dim) {
      if (dim_guard_spellable(dim, scope)) dim else NA_integer_
    })
    value <- materialize_via_hoist(
      value,
      mode = value@value@mode,
      dims = dims,
      hoist = hoist,
      logical_as_int = logical_as_int(value@value) &&
        !isTRUE(value@logical_booleanized)
    )
    indices_hoist$replay_into(hoist)
  }
  value
}

register_r2f_handler(
  "[<-",
  function(args, scope = NULL, ..., hoist = NULL) {
    # TODO: handle logical subsetting here, which must become a where a construct like:
    #   x[lgl] <- val
    # becomes
    # where (lgl)
    #   x = val
    # end where
    # ! but if {va} references {x}, it will only see the subset x, not the full {x}
    # e.g.,
    # sum(x) is not the same as `where lgl \n sum(x) \n end where`
    # ditto for ifelse() ?
    # e <- as.list(e)

    stopifnot(is_call(target_call <- args[[1L]], "["))

    value <- r2f(args[[2L]], scope, ..., hoist = hoist)
    indices_hoist <- hoist$capture()
    lhs <- compile_subscript_lhs(
      target_call,
      scope,
      ...,
      hoist = indices_hoist,
      target = "local"
    )
    value <- replacement_value_before_indices(
      value,
      indices_hoist,
      hoist,
      scope
    )

    # Subassignment cannot re-type the base variable any more than
    # whole-variable reassignment can: `x[1L] <- 2.5` on an integer `x`
    # would silently truncate where R promotes `x` to double.
    base_name <- as.character(target_call[[2L]])
    check_reassignment_narrowing(base_name, get0(base_name, scope), value@value)

    Fortran(str_flatten_lines(lhs$pre, glue("{lhs$lhs} = {value}")))
  }
)

# Validate and resolve the target of a superassignment (`x <<- v`,
# `x[i] <<- v`) to its host-scope Variable: the name must not shadow a
# closure formal or the closure's output variable, and must already exist
# in the enclosing quick() scope. Marks the host variable modified.
# Used by: `<<-`, `[<<-`, compile_subscript_lhs() (r2f-subscript-assign.R)
resolve_superassign_target <- function(name, scope) {
  formal_names <- names(formals(scope_closure(scope))) %||% character()
  if (name %in% formal_names) {
    stop("<<- targets must not shadow closure formals: ", name)
  }

  forbidden <- scope_state(scope)$forbid_superassign
  if (name %in% forbidden) {
    stop("closure must not superassign to its output variable: ", name)
  }

  host_scope <- scope_root(scope)
  host_var <- get0(name, host_scope)
  if (!inherits(host_var, Variable)) {
    stop(
      "<<- targets must resolve to an existing variable in the enclosing quick() scope: ",
      name
    )
  }

  host_var@modified <- TRUE
  host_scope[[name]] <- host_var
  scope_record_host_writes(
    scope,
    list(scope_variable_binding(name, host_scope))
  )
  host_var
}

register_r2f_handler(
  "<<-",
  function(args, scope, ..., hoist = NULL) {
    if (is.null(scope) || !identical(scope_kind(scope), "closure")) {
      stop("<<- is only supported inside local closures")
    }

    target <- args[[1L]]
    if (
      !is.null(
        out <- assignment_dispatch_call_target(
          target,
          args,
          scope,
          ...,
          hoist = hoist,
          assign_op = "<<-"
        )
      )
    ) {
      return(out)
    }

    stopifnot(is.symbol(target))
    name <- as.character(target)

    host_var <- resolve_superassign_target(name, scope)

    value <- lower_r2f_operand_in_order(args[[2L]], scope, ..., hoist = hoist)
    check_reassignment_narrowing(name, host_var, value@value)
    check_assignment_compatible(
      name,
      host_var,
      value,
      hoist = hoist,
      scope = scope
    )

    Fortran(glue("{host_var@name} = {value}"))
  }
)

register_r2f_handler(
  "[<<-",
  function(args, scope, ..., hoist = NULL) {
    if (is.null(scope) || !identical(scope_kind(scope), "closure")) {
      stop("<<- is only supported inside local closures")
    }

    stopifnot(is_call(target <- args[[1L]], "["))
    subset_call <- target

    base <- subset_call[[2L]]
    if (!is.symbol(base)) {
      stop("only superassignment to x[...] is supported")
    }
    name <- as.character(base)

    host_var <- resolve_superassign_target(name, scope)

    value <- r2f(args[[2L]], scope, ..., hoist = hoist)
    indices_hoist <- hoist$capture()
    lhs <- compile_subscript_lhs(
      subset_call,
      scope,
      ...,
      hoist = indices_hoist,
      target = "host"
    )
    value <- replacement_value_before_indices(
      value,
      indices_hoist,
      hoist,
      scope
    )
    check_reassignment_narrowing(name, host_var, value@value)
    Fortran(glue("{lhs$lhs} = {value}"))
  }
)

register_r2f_handler("=", r2f_handlers[["<-"]])
