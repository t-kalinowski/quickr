# Keep the list's names and order, including repeated bindings and unnamed
# elements. Only the underlying native arguments are deduplicated.
closure_return_var_names <- function(closure) {
  return_var_expr <- last(body(closure))
  if (is.symbol(return_var_expr)) {
    val <- as.character(return_var_expr)
    # Return named to keep interface consistent
    return(setNames(val, val))
  }
  if (is_call(return_var_expr, quote(list))) {
    args <- as.list(return_var_expr)[-1L]
    if (length(args) == 0L) {
      stop("return list must contain at least one element")
    }
    vals <- map_chr(args, as.character)
    nms <- names(args)
    if (is.null(nms)) {
      nms <- rep("", length(vals))
    }
    # validate names are syntactic when provided
    if (any(nzchar(nms))) {
      bad <- nzchar(nms) & make.names(nms) != nms
      if (any(bad)) {
        stop(
          "only syntactic names are valid, encountered: ",
          paste0(nms[bad], sep = ", ")
        )
      }
    }
    return(setNames(vals, nms))
  }
  stop("return value must be a symbol or list of symbols")
}


# The result bindings are known before lowering. SVD components become
# available only after the assignment that produced them.
expand_return_names <- function(returns, scope, is_list_return) {
  expanded <- lapply(seq_along(returns), function(i) {
    value <- returns[[i]]
    obj <- get0(value, scope, inherits = FALSE)
    if (!inherits(obj, SvdResult)) {
      return(returns[i])
    }

    components <- drop_nulls(list(d = obj@d, u = obj@u, v = obj@v))
    prefix <- names(returns)[[i]]
    if (is_list_return && nzchar(prefix)) {
      names(components) <- paste0(prefix, ".", names(components))
    }
    map_chr(components, \(var) var@name)
  })
  unlist(expanded)
}
