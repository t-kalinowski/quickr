### local variables with unspecified size are 'allocatable'. If they are bound
### to a named symbol, the manifest must mark it as allocatable.
###
### Generally, if an expression produces an array of unspecified size, even if
### it's never bound, it's still 'allocatable'. For example, an inline fortran
### `pack()` call likely still produces a corresponding `malloc()` in the
### generated code, regardless of if the output of `pack()` is bound to
### a symbol (in the case of pack specifically, the malloc is behind a
### _gfortran_pack() call.
###
### We can potentially link/mask `_malloc` and `_free` with a custom one that
### uses R_alloc(), which will automatically free after the .External() call
### returns. We can also pass along -fstack-arrays to gfortran and flang-new
### (llvm), and that will mostly get rid most of the malloc calls, instead
### allocating arrays on the C stack (which will automatically free on
### return/lngjmp), but that will run into issues with larger arrays (especially
### on windows)
###
### local vars of undefined sizes are allocatable. These will typically be
### allocated on the c stack if they are not too large, but may include a
### malloc+free call if they are large. Those might leak if we lngjmp
### away (e.g., due to an interrupt). This potential leak is a non-issue for
### now, since interrupts aren't supported yet, so there is no risk of lngjmp.
###
### When we do add support for interruptable quick functions, this potential
### leak could be guarded against by:
###
### a) linking malloc -> R_alloc() for the fortran compilation unit which
### would make the memory automatically be released after .External()
### return. Note that unlinke malloc(), R_alloc() is not thread safe, so we would need
### additional work for a `do concurrent` context to be supported.
###
### b) forcing all arrays to be stack allocated with -fstack-arrays passed
### to the gfortran/flang-new. This is not a great, since c stack limits are
### typically "small" and enforced by the OS.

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

block_tmp_element_count <- function(var) {
  var_element_count(var)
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

  n_elements <- block_tmp_element_count(var)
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

# Ordinary writers rely on storage provided by the subroutine prologue.
# Record this independently of point allocation so a later conditional
# BLAS/LAPACK write cannot suppress an earlier initializer's allocation.
require_local_assignment_allocation <- function(name, scope) {
  var <- get0(name, scope, inherits = FALSE)
  if (
    !identical(scope_kind(scope), "subroutine") ||
      !inherits(var, Variable) ||
      var@is_external
  ) {
    return(invisible())
  }
  ordinary_assignments <- scope_get(
    scope,
    "ordinary_local_assignment_names",
    character()
  )
  scope_set(
    scope,
    "ordinary_local_assignment_names",
    unique(c(ordinary_assignments, var@name))
  )
  invisible()
}

# Locals written only through BLAS/LAPACK can allocate after its guards.
# The manifest retains prologue allocation if ordinary assignments also
# write this local; their shape checks and scalar fills require storage.
allocate_reusable_local_output_at_point <- function(dest, scope, hoist) {
  stopifnot(inherits(dest, Variable), inherits(scope, "quickr_scope"))
  assert_hoist_env(hoist)

  if (
    !identical(scope_kind(scope), "subroutine") ||
      isTRUE(dest@is_external) ||
      !is.na(var_element_count(dest)) ||
      !subroutine_local_allocatable(dest, scope)
  ) {
    return(invisible(dest))
  }

  return_names <- scope_get(scope, "return_names", character()) %||%
    character()
  return_fortran_names <- vapply(
    return_names,
    fortranize_name,
    character(1L)
  )
  if (tolower(dest@name) %in% tolower(return_fortran_names)) {
    return(invisible(dest))
  }

  point_allocated <- scope_get(
    scope,
    "point_allocated_local_names",
    character()
  )
  scope_set(
    scope,
    "point_allocated_local_names",
    unique(c(point_allocated, dest@name))
  )
  hoist$emit(glue(
    "if (.not. allocated({dest@name})) allocate({dest@name}({dims2f(dest@dims, scope)}))"
  ))
  invisible(dest)
}
