# Automatic arrays with runtime sizes can overflow the stack on flang.
# Allocate large or dynamic locals explicitly when their sizes are known.
# Deferred shapes can instead allocate on assignment. Fortran releases
# allocatables on normal scope exit. Future interrupt support must also
# account for compiler-created temporaries and exits through longjmp.

block_tmp_allocatable_threshold <- 16L

subroutine_local_allocatable_threshold_bytes <- 256L * 1024L

# A capture's pointer is valid after the operand has been evaluated.
# A local copy or a compound dimension can carry the same constraint.
needs_local_extent <- function(dims) {
  for (dim in dims) {
    if (!is.call(dim)) {
      next
    }
    if (isTRUE(dim$at_use) || needs_local_extent(as.list(dim)[-1L])) {
      return(TRUE)
    }
  }
  FALSE
}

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

# Fortran allocates a deferred local on whole-array assignment. Scalar
# fills and writers that populate an array in place need storage first.
allocate_to_shape <- function(target, shape, hoist, scope) {
  # Read through the current binding, but resize only the owned array.
  name <- if (is.null(target@capture_storage)) {
    target@name
  } else {
    target@capture_storage@name
  }
  dims <- vapply(
    shape,
    function(dim) {
      if (is_scalar_na(dim) || !dim_guard_spellable(dim, scope)) {
        stop(
          "a deferred local fill requires known result extents",
          call. = FALSE
        )
      }
      expr <- dims2f(list(dim), scope)
      # A storage inquiry such as length(out) must run before deallocation.
      if (target@name %in% dimension_symbols(dim, include_storage = TRUE)) {
        return(as.character(materialize_via_hoist(
          expr,
          "integer",
          NULL,
          hoist,
          integer_kind = "c_ptrdiff_t"
        )))
      }
      if (nzchar(expr)) expr else "1"
    },
    character(1L)
  )
  mismatches <- vapply(
    seq_along(dims),
    function(axis) {
      glue("size({name}, {axis}, kind=c_ptrdiff_t) /= ({dims[[axis]]})")
    },
    character(1L)
  )
  condition <- paste(mismatches, collapse = " .or. ")
  hoist$emit(glue(
    "
    if (allocated({name})) then
      if ({condition}) deallocate({name})
    end if
    if (.not. allocated({name})) allocate({name}({str_flatten_commas(dims)}))
    "
  ))
}

# A named result cannot use a conditional capture's size on entry.
# The first writer can run more than once, with a new shape each time.
prepare_local_output <- function(target, scope, hoist) {
  if (!target@modified && needs_local_extent(target@dims)) {
    allocate_to_shape(target, target@dims, hoist, scope)
  }
}

# The first writer can defer a dynamic local's allocation until after its
# input guards. Any later matrix writer must also ensure storage before
# checking its shape, since an earlier write may have been skipped.
prepare_local_storage <- function(dest, scope, hoist, first_writer_allocates) {
  prepare_local_output(dest, scope, hoist)
  if (first_writer_allocates) {
    dest@allocate_at_write <- scope_kind(scope) == "subroutine" &&
      !dest@is_external &&
      is.na(var_element_count(dest)) &&
      subroutine_local_allocatable(dest, scope)
  }
  if (dest@allocate_at_write) {
    hoist$emit(glue(
      "if (.not. allocated({dest@name})) allocate({dest@name}({dims2f(dest@dims, scope)}))"
    ))
  }
  dest
}
