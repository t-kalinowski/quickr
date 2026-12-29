# Matrix parsing helpers

# Unwrap t() calls to infer transpose flags and normalize scalars/vectors.
# The double casts here are correct and intentional: this path only feeds
# matrix-multiplication handlers (%*%, crossprod, ...), and R's matrix
# products always return double. The standalone t() handler preserves mode.
unwrap_transpose_arg <- function(arg, scope, ..., hoist) {
  arg_unwrapped <- unwrap_parens(arg)
  if (
    is_builtin_call(arg_unwrapped, "t", scope) && length(arg_unwrapped) == 2L
  ) {
    inner_arg <- unwrap_parens(arg_unwrapped[[2L]])
    inner <- r2f(inner_arg, scope, ..., hoist = hoist)
    inner <- blas_double_operand(inner, "%*%")
    if (inner@value@rank == 2L) {
      return(list(value = inner, trans = "T"))
    } else if (inner@value@rank == 1L) {
      len <- inner@value@dims[[1L]]
      val <- Variable("double", list(1L, len))
      source <- if (passes_as_scalar(inner@value)) glue("[{inner}]") else inner
      return(list(
        value = Fortran(
          glue("reshape({source}, [1, {bind_dim_int(len)}])"),
          val
        ),
        trans = "N"
      ))
    } else if (inner@value@rank == 0L) {
      return(list(value = inner, trans = "N"))
    } else {
      stop("t() only supports rank 0-2 inputs")
    }
  }
  value <- r2f(arg, scope, ..., hoist = hoist)
  value <- blas_double_operand(value, "%*%")
  list(value = value, trans = "N")
}

# Extract a logical argument or use the provided default.
logical_arg_or_default <- function(args, name, default, context) {
  val <- args[[name]] %||% default
  if (is.null(val)) {
    return(default)
  }
  if (!is.logical(val) || length(val) != 1L || is.na(val)) {
    stop(context, " only supports literal ", name, " = TRUE/FALSE")
  }
  val
}

# r2f() has already matched diag() arguments with match.call().
diag_call_args <- function(args) {
  list(
    x = args$x,
    nrow = args$nrow,
    ncol = args$ncol,
    has_nrow = !is.null(args$nrow),
    has_ncol = !is.null(args$ncol),
    identity = length(args) == 1L
  )
}
