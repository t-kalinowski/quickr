# r2f-reductions-helpers.R
# Generic helpers for reduction operations.

lower_reduction_arg <- function(arg, scope, hoist) {
  x <- r2f(arg, scope, hoist = hoist, use = "reduction")
  mask <- x@mask
  x@mask <- NULL
  list(value = x, mask = mask)
}

# Convert a linear 1D index to multi-dimensional subscripts.
# Used by: r2f-reductions.R, r2f-subscript.R, r2f-control-flow.R
linear_subscripts_from_1d <- function(base_name, rank, idx) {
  stopifnot(is_string(base_name), is_wholenumber(rank), inherits(idx, Fortran))
  # Linear indexing selects one element. A replacement can still carry
  # its singleton section because each axis of a normal slice retains rank.
  if (!is.null(idx@section)) {
    idx <- idx@section[[1L]]
  }
  k <- glue("int({idx}, kind=c_int)")
  tmp <- glue("({k} - 1_c_int)")
  subs <- character(rank)
  if (rank == 1L) {
    subs[[1L]] <- k
    return(subs)
  }

  for (axis in seq_len(rank - 1L)) {
    dim_size <- glue("size({base_name}, {axis})")
    subs[[axis]] <- glue("(mod({tmp}, {dim_size}) + 1_c_int)")
    tmp <- glue("({tmp} / {dim_size})")
  }
  subs[[rank]] <- glue("({tmp} + 1_c_int)")
  subs
}
