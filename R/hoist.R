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

  declare_tmp <- function(mode, dims, logical_as_int = FALSE) {
    stopifnot(
      is_string(mode),
      is.null(dims) || is.list(dims),
      is_bool(logical_as_int)
    )
    scope_unique_var(
      ensure_block_scope(),
      mode = mode,
      dims = dims,
      logical_as_int = logical_as_int
    )
  }

  allocation_guard_at_point <- function(var) {
    stopifnot(inherits(var, Variable))
    if (!block_tmp_allocatable(var, block_scope)) {
      return(character())
    }
    point_allocated <<- union(point_allocated, var@name)
    glue(
      "if (.not. allocated({var@name})) allocate({var@name}({dims2f(var@dims, block_scope)}))"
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
    h$declare_tmp <- declare_tmp
    h$allocation_guard_at_point <- allocation_guard_at_point

    # The lookup scope of a default argument can differ from the procedure
    # emitting its read. A branch block still belongs to that procedure.
    h$read_variable <- function(name, lookup) {
      var <- scope_read_variable(name, lookup)
      if (scope_is_closure(procedure) && inherits(var, Variable)) {
        binding <- scope_variable_binding(name, lookup)
        if (identical(binding$scope, scope_root(procedure))) {
          scope_record_host_reads(procedure, list(binding))
        }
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
  logical_as_int = FALSE
) {
  stopifnot(is.environment(hoist))
  tmp <- hoist$declare_tmp(
    mode = mode,
    dims = dims,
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

# Replay statements captured while lowering one operand before the next
# operand is lowered. runif() is the only effectful expression that remains
# inline; materialize it so its RNG effect also happens at this point.
finish_captured_operand <- function(operand, captured_hoist, hoist) {
  stopifnot(
    inherits(operand, Fortran),
    inherits(captured_hoist, "environment"),
    inherits(hoist, "environment")
  )

  if (
    inherits(operand@value, Variable) &&
      grepl("unif_rand()", as.character(operand), fixed = TRUE)
  ) {
    tmp <- hoist$declare_tmp(
      mode = operand@value@mode,
      dims = operand@value@dims,
      logical_as_int = logical_as_int(operand@value) &&
        !isTRUE(operand@logical_booleanized)
    )
    captured_hoist$replay_into(hoist, glue("{tmp@name} = {operand}"))
    return(Fortran(tmp@name, tmp))
  }
  if (!captured_hoist$is_empty()) {
    captured_hoist$replay_into(hoist)
  }
  operand
}

preserve_captured_errors <- function(expr, captured_hoist, hoist) {
  tryCatch(
    expr,
    error = function(error) {
      # The lazy branch owns the diagnostic, but earlier operand effects
      # must reach that branch before the error is propagated.
      if (!captured_hoist$is_empty()) {
        captured_hoist$replay_into(hoist)
      }
      stop(error)
    }
  )
}

# Known limitation: an earlier operand is not copied before a later local
# closure mutates its host bindings. General operand snapshots, including
# runif() bounds and reduction arguments, are deferred. Assignment-valued
# operands are also unsupported: assignment handlers emit statements.
lower_r2f_operand_in_order <- function(
  arg,
  scope,
  ...,
  hoist,
  reject_runtime_guard = FALSE,
  runtime_guard_message = NULL
) {
  stopifnot(
    is_bool(reject_runtime_guard),
    !reject_runtime_guard || is_string(runtime_guard_message)
  )
  if (is.symbol(arg) || is_scalar_atomic(arg)) {
    return(r2f(arg, scope, ..., hoist = hoist))
  }

  captured_hoist <- hoist$capture()
  operand <- preserve_captured_errors(
    r2f(arg, scope, ..., hoist = captured_hoist),
    captured_hoist,
    hoist
  )
  if (reject_runtime_guard && captured_hoist$has_runtime_guard) {
    stop(runtime_guard_message, call. = FALSE)
  }
  finish_captured_operand(operand, captured_hoist, hoist)
}
