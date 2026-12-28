# Lower an sapply assignment to one callback and a loop over the input.

is_sapply_call <- function(x) is.call(x) && identical(x[[1L]], quote(sapply))

compile_sapply_assignment <- function(
  out_name,
  call_expr,
  scope,
  hoist,
  parallel = NULL
) {
  stopifnot(is_string(out_name), is_sapply_call(call_expr))
  args <- as.list(call_expr)[-1L]
  if (length(args) < 2L) {
    stop("sapply() requires at least 2 arguments")
  }

  seq_call <- args[[1L]]
  fun_expr <- args[[2L]]
  simplify <- args$simplify
  if (!is.null(simplify) && !is_missing(simplify)) {
    if (is_string(simplify) && identical(simplify, "array")) {
      # ok
    } else if (is_bool(simplify) && isTRUE(simplify)) {
      simplify <- NULL
    } else {
      stop('Only `sapply(..., simplify = "array")` is supported.')
    }
  }

  out_var <- get0(out_name, scope)
  target_exists <- inherits(out_var, Variable)
  if (target_exists) {
    if (out_var@rank < 1L) {
      stop("sapply() output must be an array: ", out_name)
    }
    if (
      out_var@rank > 2L && (is.null(simplify) || !identical(simplify, "array"))
    ) {
      stop('sapply() that returns arrays requires `simplify = "array"`.')
    }
  }

  env <- environment(scope_closure(scope))
  if (is.symbol(fun_expr)) {
    fun_name <- as.character(fun_expr)
    closure_obj <- scope[[fun_name]]
    if (!inherits(closure_obj, LocalClosure)) {
      stop("unsupported FUN in sapply(): ", fun_name)
    }
    proc_name <- fun_name
  } else if (is_function_call(fun_expr)) {
    proc_name <- scope_unique_proc(scope)
    closure_obj <- as_local_closure(fun_expr, env, scope, name = proc_name)
  } else {
    stop("unsupported FUN in sapply(); use a local closure or function(i) ...")
  }

  formal_names <- names(formals(closure_obj@fun)) %||% character()
  if (length(formal_names) != 1L || any(!nzchar(formal_names))) {
    stop("sapply() FUN must have exactly one named argument")
  }

  seq_call_unwrapped <- seq_call
  while (
    is_call(seq_call_unwrapped, quote(`(`)) && length(seq_call_unwrapped) == 2L
  ) {
    seq_call_unwrapped <- seq_call_unwrapped[[2L]]
  }
  index_iterable <- is_call(seq_call_unwrapped, quote(seq_len)) ||
    is_call(seq_call_unwrapped, quote(seq_along))

  iterable_len_expr <- NULL
  iterable_storage <- NULL
  iterable_tmp_assign <- NULL
  iterable_value <- NULL
  iterable_binding <- NULL

  if (index_iterable) {
    seq_val <- r2f(seq_call, scope, calls = "for", hoist = hoist)
    if (!is.null(seq_val@value)) {
      iterable_len_expr <- value_length_expr(seq_val@value)
    }
    formal_vars <- list(
      Variable(mode = "integer", name = formal_names[[1L]])
    )
    names(formal_vars) <- formal_names
  } else {
    iterable_val <- r2f(seq_call, scope, calls = "sapply", hoist = hoist)
    if (is.null(iterable_val@value) || is.null(iterable_val@value@mode)) {
      stop("sapply() iterable must have a value")
    }
    iterable_value <- iterable_val@value

    iterable_len_expr <- value_length_expr(iterable_value)

    if (is.symbol(seq_call_unwrapped)) {
      iterable_binding <- scope_variable_binding(
        as.character(seq_call_unwrapped),
        scope
      )
    }

    formal_vars <- list(
      Variable(mode = iterable_value@mode, name = formal_names[[1L]])
    )
    names(formal_vars) <- formal_names
  }
  res_var <- if (target_exists) {
    res_dims <- if (out_var@rank == 1L) {
      NULL
    } else {
      out_var@dims[seq_len(out_var@rank - 1L)]
    }
    res_out <- Variable(mode = out_var@mode, dims = res_dims)
    if (logical_as_int(out_var)) {
      res_out@logical_as_int <- TRUE
    }
    res_out
  } else {
    Variable(is_return = out_name %in% scope_state(scope)$return_names)
  }

  proc <- compile_internal_subroutine(
    proc_name,
    closure_obj,
    formal_vars,
    res_var,
    forbid_superassign = out_name,
    defer_errors = hoist$defer_errors
  )

  if (!is.null(parallel) || scope_in_openmp(scope)) {
    check_openmp_captured_writes(proc$host_writes)
  }

  if (!target_exists) {
    inferred <- proc$res_var
    if (is.null(inferred@mode)) {
      stop("internal error: could not infer sapply() output type")
    }
    res_var <- inferred

    if (is.null(iterable_len_expr) || is_scalar_na(iterable_len_expr)) {
      stop("sapply() requires a vector input with a known length")
    }
    if (
      res_var@rank > 1L && (is.null(simplify) || !identical(simplify, "array"))
    ) {
      stop('sapply() that returns arrays requires `simplify = "array"`.')
    }
    out_dims <- if (res_var@rank == 0L) {
      list(iterable_len_expr)
    } else {
      c(res_var@dims, list(iterable_len_expr))
    }
    out_var <- Variable(mode = res_var@mode, dims = out_dims, name = out_name)
    if (logical_as_int(res_var)) {
      out_var@logical_as_int <- TRUE
    }
    scope[[out_name]] <- out_var
  }

  if (!index_iterable) {
    # Named storage can be read directly when neither the callback nor the
    # result assignment can change it. Compare binding identities so writes
    # through forwarded formals and shadowed names retain their meaning.
    reuse_iterable <- !is.null(iterable_binding) &&
      !identical(iterable_value@name, out_var@name) &&
      !any(vapply(proc$host_writes, identical, logical(1L), iterable_binding))
    if (reuse_iterable) {
      iterable_storage <- iterable_value
    } else {
      iterable_storage <- scope_unique_var(
        scope,
        mode = iterable_value@mode,
        dims = iterable_value@dims
      )
      iterable_tmp_assign <- glue("{iterable_storage@name} = {iterable_val}")
    }
  }

  proc <- scope_register_call(scope, proc)

  out_target <- out_name
  post_stmts <- character()
  if (out_name %in% all.vars(body(closure_obj@fun), functions = FALSE)) {
    tmp_out <- hoist$declare_tmp(
      mode = out_var@mode,
      dims = out_var@dims,
      logical_as_int = logical_as_int(out_var)
    )
    out_target <- tmp_out@name
    post_stmts <- glue("{out_name} = {out_target}")
  }

  idx <- scope_unique_var(scope, "integer")
  last_i <- if (index_iterable) {
    if (is.null(iterable_len_expr) || is_scalar_na(iterable_len_expr)) {
      NULL
    } else {
      r2f(iterable_len_expr, scope, hoist = hoist)
    }
  } else if (passes_as_scalar(iterable_value)) {
    "1_c_int"
  } else {
    glue("size({iterable_storage@name})")
  }
  if (is.null(last_i)) {
    stop("sapply() requires a vector input with a known length")
  }

  res_target <- if (out_var@rank == 1L) {
    glue("{out_target}({idx@name})")
  } else {
    subs <- c(rep(":", out_var@rank - 1L), idx@name)
    glue("{out_target}({str_flatten_commas(subs)})")
  }
  if (passes_as_scalar(out_var)) {
    res_target <- out_target
  }

  element_designator <- if (index_iterable) {
    idx@name
  } else if (passes_as_scalar(iterable_value)) {
    iterable_storage@name
  } else if (iterable_value@rank == 1L) {
    glue("{iterable_storage@name}({idx@name})")
  } else {
    subs <- linear_subscripts_from_1d(
      iterable_storage@name,
      iterable_value@rank,
      Fortran(idx@name, idx)
    )
    glue("{iterable_storage@name}({str_flatten_commas(subs)})")
  }
  if (!index_iterable && logical_as_int(iterable_storage)) {
    element_designator <- glue("({element_designator} /= 0_c_int)")
  }

  call_args <- str_flatten_commas(c(
    element_designator,
    res_target
  ))

  out_var@modified <- TRUE
  scope[[out_name]] <- out_var

  directives <- openmp_directives(parallel)
  if (!is.null(parallel)) {
    scope_mark_uses_openmp(scope)
  }
  error_check_inner <- quickr_error_return_if_set(
    scope,
    in_openmp = !is.null(parallel) || scope_in_openmp(scope),
    uses_errors = proc$uses_errors
  )
  error_check_after <- if (!is.null(parallel)) {
    quickr_error_return_if_set(scope, uses_errors = proc$uses_errors)
  } else {
    ""
  }
  loop_header <- glue("do {idx@name} = 1_c_int, {last_i}")
  prefix <- str_flatten_lines(
    if (!index_iterable) iterable_tmp_assign else NULL,
    str_flatten_lines(directives$prefix, loop_header)
  )
  Fortran(glue(
    "
    {prefix}
      call {proc$name}({call_args})
      {error_check_inner}
    end do
    {str_flatten_lines(directives$suffix)}
    {error_check_after}
    {str_flatten_lines(post_stmts)}
    "
  ))
}
