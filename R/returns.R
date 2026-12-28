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
    # Use provided names when present; fallback to symbol names
    # nms <- ifelse(nzchar(nms), nms, vals)
    return(setNames(vals, nms))
  }
  ## is it redundent ? new_fortran_subroutine also errors ?
  stop("return value must be a symbol or list of symbols")
}


scope_return_var_names <- function(scope) {
  stopifnot(inherits(scope, "quickr_scope"))
  return_var_names <- closure_return_var_names(scope_closure(scope))
  if (!length(return_var_names)) {
    return(return_var_names)
  }

  is_list_return <- is_call(last(body(scope_closure(scope))), quote(list))
  values <- unname(return_var_names)
  names_in <- names(return_var_names)
  if (is.null(names_in)) {
    names_in <- rep("", length(values))
  }

  expanded_values <- character()
  expanded_names <- character()

  for (i in seq_along(values)) {
    value <- values[[i]]
    name <- names_in[[i]]
    obj <- get0(value, scope, inherits = FALSE)
    if (inherits(obj, SvdResult)) {
      comps <- list(d = obj@d, u = obj@u, v = obj@v)
      comps <- drop_nulls(comps)
      comp_names <- names(comps)
      name_prefix <- if (!is_list_return && identical(name, value)) "" else name
      if (nzchar(name_prefix)) {
        comp_names <- paste0(name_prefix, ".", comp_names)
      }
      expanded_values <- c(
        expanded_values,
        map_chr(comps, \(var) var@name)
      )
      expanded_names <- c(expanded_names, comp_names)
      next
    }

    expanded_values <- c(expanded_values, value)
    expanded_names <- c(expanded_names, name)
  }

  names(expanded_values) <- expanded_names
  expanded_values
}
