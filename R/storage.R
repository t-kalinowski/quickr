# Automatic arrays with runtime sizes can overflow the stack on flang.
# Allocate large or dynamic locals explicitly when their sizes are known.
# Deferred shapes can instead allocate on assignment. Fortran releases
# allocatables on normal scope exit. Future interrupt support must also
# account for compiler-created temporaries and exits through longjmp.

block_tmp_allocatable_threshold <- 16L

subroutine_local_allocatable_threshold_bytes <- 256L * 1024L

var_element_count <- function(var) {
  stopifnot(inherits(var, Variable))
  dims <- var@dims
  stopifnot(is.list(dims), length(dims) > 0L)
  sizes <- vapply(
    dims,
    function(axis) {
      if (is.integer(axis) && length(axis) == 1L && !is.na(axis)) {
        axis
      } else {
        NA_integer_
      }
    },
    integer(1)
  )
  if (anyNA(sizes)) {
    return(NA_integer_)
  }
  prod(as.numeric(sizes))
}

var_storage_bytes <- function(var) {
  stopifnot(inherits(var, Variable))
  switch(
    var@mode,
    double = 8,
    integer = if (identical(var@integer_kind, "c_ptrdiff_t")) {
      .Machine$sizeof.pointer
    } else {
      4
    },
    complex = 16,
    logical = 4,
    raw = 1,
    stop("var_storage_bytes() does not support mode: ", var@mode)
  )
}

# Dynamic constructor locals and their aliases are allocated in the prologue.
# Finite/range validation and allocation after such checks are deferred. Moving
# allocation into a loop must also handle already-allocated locals on re-entry.
subroutine_local_allocatable <- function(
  var,
  scope,
  max_stack_bytes = subroutine_local_allocatable_threshold_bytes
) {
  stopifnot(inherits(var, Variable))
  if (passes_as_scalar(var) || is.null(var@dims)) {
    return(FALSE)
  }

  # For declarations like `type(a = double(NA, NA))`, substitute_declared_sizes()
  # rewrites NA axes to `a__dim_*` symbols. Those sizes are not available for
  # explicit allocation, so treat these as implicitly-sized locals.
  if (has_self_size_dims(var)) {
    return(FALSE)
  }

  # If any dimension is deferred-shape (":"), don't emit an explicit allocate().
  # Those locals are expected to be allocated implicitly (e.g., on assignment).
  dims <- dims2f(var@dims, scope)
  if (!nzchar(dims) || grepl(":", dims, fixed = TRUE)) {
    return(FALSE)
  }

  n_elements <- var_element_count(var)
  if (is.na(n_elements)) {
    return(TRUE)
  }

  as.numeric(n_elements) * var_storage_bytes(var) > max_stack_bytes
}

# Keep small, fixed temporaries as automatic arrays. Flang uses alloca
# for block locals even for large runtime shapes, so allocate the rest
# explicitly on the heap.
block_tmp_allocatable <- function(
  var,
  scope,
  max_stack_elements = block_tmp_allocatable_threshold
) {
  stopifnot(inherits(var, Variable))
  if (
    !inherits(scope, "quickr_scope") || !identical(scope_kind(scope), "block")
  ) {
    return(FALSE)
  }
  if (passes_as_scalar(var) || is.null(var@dims)) {
    return(FALSE)
  }

  dims <- dims2f(var@dims, scope)
  if (!nzchar(dims) || grepl(":", dims, fixed = TRUE)) {
    return(FALSE)
  }

  n_elements <- var_element_count(var)
  is.na(n_elements) || n_elements > max_stack_elements
}

block_tmp_allocation_lines <- function(vars, scope) {
  stopifnot(is.list(vars))
  allocs <- lapply(vars, function(var) {
    if (!block_tmp_allocatable(var, scope)) {
      return(NULL)
    }
    dims <- dims2f(var@dims, scope)
    glue("allocate({var@name}({dims}))")
  })
  unlist(allocs, use.names = FALSE)
}

# Ordinary assignments, including scalar fills, rely on storage supplied
# by the prologue. Track them independently of the order of BLAS writes.
record_ordinary_assignment <- function(name, scope) {
  state <- scope_state(scope)
  var <- get0(name, scope, inherits = FALSE)
  if (
    state$kind == "subroutine" && inherits(var, Variable) && !var@is_external
  ) {
    state$ordinary_writes <- union(state$ordinary_writes, tolower(var@name))
  }
  invisible()
}

# A conditional BLAS write may never run. Once we allocate at a write,
# every later use as a BLAS destination needs the same allocation guard
# before asking SIZE() for stored extents. Both reserved destinations
# and existing bindings already mark return variables as external.
allocate_blas_local <- function(dest, scope, hoist, at_point) {
  state <- scope_state(scope)
  name <- tolower(dest@name)
  if (
    state$kind != "subroutine" ||
      (!at_point && !name %in% state$point_allocations) ||
      dest@is_external ||
      !is.na(var_element_count(dest)) ||
      !subroutine_local_allocatable(dest, scope)
  ) {
    return(invisible())
  }

  state$point_allocations <- union(state$point_allocations, name)
  hoist$emit(glue(
    "if (.not. allocated({dest@name})) allocate({dest@name}({dims2f(dest@dims, scope)}))"
  ))
}

# Only locals allocated exclusively by their writers can skip the prologue.
needs_prologue_allocation <- function(var, scope) {
  state <- scope_state(scope)
  name <- tolower(var@name)
  name %in% state$ordinary_writes || !name %in% state$point_allocations
}
