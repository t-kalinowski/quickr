# A statement owns the temporary declarations and allocation sites for
# all its operands. Capturing an operand gives it a separate stream of code
# while keeping those temporaries visible to the rest of the statement.
new_hoist <- function(
  scope,
  defer_errors = scope_state(scope)$defer_errors,
  procedure = scope
) {
  block_scope <- NULL
  point_allocated <- character()

  ensure_block_scope <- function() {
    if (is.null(block_scope)) {
      block_scope <<- new_scope(NULL, parent = scope, kind = "block")
    }
    block_scope
  }

  declare_tmp <- function(
    mode,
    dims,
    logical_as_int = FALSE,
    integer_kind = "c_int"
  ) {
    stopifnot(
      is_string(mode),
      is.null(dims) || is.list(dims),
      is_bool(logical_as_int)
    )
    scope_unique_var(
      ensure_block_scope(),
      mode = mode,
      dims = dims,
      integer_kind = integer_kind,
      logical_as_int = logical_as_int
    )
  }

  allocation_guard_at_point <- function(var, like) {
    stopifnot(inherits(var, Variable))
    if (!block_tmp_allocatable(var, block_scope)) {
      return(character())
    }
    point_allocated <<- union(point_allocated, var@name)
    # Storage is visible here even when it cannot appear in a caller's
    # result declaration. Keep the declared dimensions on the result.
    dims <- storage_dimension_view(like)@dims
    glue(
      "if (.not. allocated({var@name})) allocate({var@name}({dims2f(dims, block_scope)}))"
    )
  }

  render_block <- function(stmts) {
    vars <- scope_vars(block_scope)
    decls <- emit_local_decls(vars, block_scope)
    prologue <- keep(vars, \(var) !var@name %in% point_allocated)
    allocs <- block_tmp_allocation_lines(prologue, block_scope)
    emit_block(decls, c(allocs, stmts))
  }

  new_buffer <- function(owns_block = FALSE) {
    lines <- character()
    h <- new.env(parent = emptyenv())
    h$defer_errors <- defer_errors
    h$has_runtime_guard <- FALSE
    h$pending_reads <- list()
    h$pending_rng <- FALSE
    h$declare_tmp <- declare_tmp
    h$allocation_guard_at_point <- allocation_guard_at_point

    h$read_binding <- function(binding) {
      if (identical(binding$scope, scope_root(procedure))) {
        h$pending_reads <- c(h$pending_reads, list(binding))
        scope_record_host_reads(procedure, list(binding))
      }
    }

    # The lookup scope of a default argument can differ from the procedure
    # emitting its read. A branch block still belongs to that procedure.
    h$read_variable <- function(name, lookup) {
      var <- scope_read_variable(name, lookup)
      if (inherits(var, Variable)) {
        h$read_binding(scope_variable_binding(name, lookup))
      }
      var
    }

    h$emit <- function(..., guard = FALSE) {
      lines <<- c(
        lines,
        as.character(unlist(c(character(), ...), use.names = FALSE))
      )
      if (guard) {
        h$has_runtime_guard <- TRUE
      }
      invisible()
    }

    h$declare_tmp_at_point <- function(mode, dims, logical_as_int = FALSE) {
      var <- declare_tmp(mode, dims, logical_as_int)
      if (block_tmp_allocatable(var, block_scope)) {
        point_allocated <<- c(point_allocated, var@name)
        h$emit(glue("allocate({var@name}({dims2f(var@dims, block_scope)}))"))
      }
      var
    }

    h$is_empty <- function() {
      !length(lines) && (!owns_block || is.null(block_scope))
    }

    h$render <- function(code = character()) {
      stmts <- str_split_lines(lines, code)
      if (owns_block && !is.null(block_scope)) {
        stmts <- render_block(stmts)
      }
      str_flatten_lines(stmts)
    }

    h$replay_into <- function(target, code = character()) {
      if (h$is_empty() && !length(code)) {
        return(invisible())
      }
      target$emit(h$render(code), guard = h$has_runtime_guard)
    }

    h$capture <- new_buffer
    # A branch with a shorter lifetime needs its own declarations. Its
    # diagnostic policy comes from the enclosing procedure, as for a statement.
    h$capture_block <- function() {
      new_hoist(ensure_block_scope(), procedure = procedure)
    }
    h
  }

  new_buffer(owns_block = TRUE)
}

# Materialize `code` into a hoisted temporary and return the temporary.
# Handlers share the current statement's hoist with recursive operands.
# Used by: hoist_unless_name(), r2f-constructors.R, r2f-subscript.R,
#          r2f-rev.R
materialize_via_hoist <- function(
  code,
  mode,
  dims,
  hoist,
  logical_as_int = FALSE,
  integer_kind = "c_int"
) {
  stopifnot(is.environment(hoist))
  tmp <- hoist$declare_tmp(
    mode = mode,
    dims = dims,
    integer_kind = integer_kind,
    logical_as_int = logical_as_int
  )
  hoist$emit(glue("{tmp@name} = {code}"))
  Fortran(tmp@name, tmp)
}

# Hoist `x` into a temporary variable unless it already renders as a bare
# variable name or scalar literal. Use this whenever the same operand is
# spliced into generated code more than once: Fortran evaluates actual
# arguments before the call, so repeating an expression duplicates its side
# effects (e.g. RNG state via runif()).
hoist_unless_name <- function(x, hoist, hoist_literals = FALSE) {
  stopifnot(inherits(x, Fortran), inherits(x@value, Variable))
  code <- trimws(as.character(x))
  if (!is.null(x@value@name) && identical(code, x@value@name)) {
    return(x)
  }
  # Array-shaped fills still need storage, e.g. matrix(numeric(6), 3, 2).
  # Some callers also need literals evaluated at runtime to avoid constant
  # division/domain errors, including in branches that will not execute.
  if (
    !hoist_literals &&
      passes_as_scalar(x@value) &&
      grepl("^-?[0-9]+(\\.[0-9]+)?(_c_(int|double))?$", code)
  ) {
    return(x)
  }
  materialize_via_hoist(
    x,
    mode = x@value@mode,
    dims = x@value@dims,
    hoist = hoist,
    logical_as_int = logical_as_int(x@value) &&
      !isTRUE(x@logical_booleanized)
  )
}

# Name of the call one frame above the current handler ("" at top level).
# Materialization decisions branch on it: a fill constructor or
# matrix(scalar, ...) may stay a scalar only where the parent broadcasts,
# spreads, or pads it.
# Used by: r2f-constructors.R
parent_call_name <- function(calls) {
  if (length(calls) >= 2L) calls[[length(calls) - 1L]] else ""
}

# Scalar literal optimizations can make enclosing arithmetic constant too.
# Keep those operands at runtime. Preserve the array hoists in lazy branches
# without adding array allocations to ordinary arithmetic.
hoist_domain_operand <- function(x, hoist) {
  stopifnot(inherits(x, Fortran), inherits(x@value, Variable))
  if (passes_as_scalar(x@value) || hoist$defer_errors) {
    return(hoist_unless_name(x, hoist, hoist_literals = TRUE))
  }
  x
}

# Unlike hoist_unless_name(), this must also copy a bare variable.
save_operand <- function(value, hoist) {
  if (!is.null(value@section)) {
    # Keep a section as a triplet, without creating an index vector.
    bounds <- lapply(value@section, function(bound) {
      if (is.numeric(bound@r) || bound@value@is_temporary) {
        return(bound)
      }
      save_operand(bound, hoist)
    })
    return(subscript_section(bounds, value@value))
  }
  saved <- materialize_via_hoist(
    value,
    mode = value@value@mode,
    dims = value@value@dims,
    hoist = hoist,
    integer_kind = value@value@integer_kind,
    logical_as_int = logical_as_int(value@value) && !value@logical_booleanized
  )
  saved@value@input_shape <- value@value@input_shape
  saved
}

# Lower once, keeping each value with its own statements. A consumer may
# need all argument types before it knows how to use them. For instance,
# min() can skip empty inputs only after choosing the common result mode.
capture_operands <- function(args, scope, hoist, lower, guard_error = NULL) {
  operands <- vector("list", length(args))
  names(operands) <- names(args)
  for (i in seq_along(args)) {
    h <- hoist$capture()
    result <- tryCatch(
      scope_capture_writes(scope, lower(args[[i]], h)),
      error = function(error) {
        # The enclosing lazy branch owns the diagnostic. Retain the work
        # preceding it, including the prefix of the failing operand.
        for (j in seq_len(i - 1L)) {
          operands[[j]]$hoist$replay_into(hoist)
        }
        h$replay_into(hoist)
        stop(error)
      }
    )
    # A rejected promise must never run the guard that made it ineligible.
    if (!is.null(guard_error) && h$has_runtime_guard) {
      stop(guard_error, call. = FALSE)
    }

    operand <- result$value
    operand$hoist <- h
    operand$writes <- result$writes
    value <- operand$value
    if (!is.null(value@value) && !value@value@is_temporary) {
      if (h$pending_rng) {
        operand$value <- save_operand(value, h)
      } else {
        operand$reads <- h$pending_reads
      }
    }
    operands[[i]] <- operand
  }
  operands
}

# An inline combination uses the values after all statements have run.
# Preserve an earlier value before replaying the first conflicting write.
replay_operands <- function(operands, hoist) {
  for (i in seq_along(operands)) {
    operand <- operands[[i]]
    if (length(operand$writes)) {
      for (j in seq_len(i - 1L)) {
        if (bindings_overlap(operands[[j]]$reads, operand$writes)) {
          operands[[j]]$value <- save_operand(operands[[j]]$value, hoist)
          operands[[j]]$reads <- NULL
        }
      }
    }
    operand$hoist$replay_into(hoist)
  }
  for (operand in operands) {
    hoist$pending_reads <- c(hoist$pending_reads, operand$reads)
  }
  operands
}

lower_ordered <- function(args, scope, hoist, lower, guard_error = NULL) {
  operands <- capture_operands(args, scope, hoist, lower, guard_error)
  replay_operands(operands, hoist)
}

lower_operands_in_order <- function(
  args,
  scope,
  ...,
  hoist,
  guard_error = NULL
) {
  if (!any(map_lgl(args, is.call))) {
    return(lapply(args, r2f, scope, ..., hoist = hoist))
  }
  results <- lower_ordered(
    args,
    scope,
    hoist,
    function(arg, h) list(value = r2f(arg, scope, ..., hoist = h)),
    guard_error = guard_error
  )
  lapply(results, `[[`, "value")
}

lower_r2f_operand_in_order <- function(arg, scope, ...) {
  lower_operands_in_order(list(arg), scope, ...)[[1L]]
}
