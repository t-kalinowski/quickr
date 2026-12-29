# Match actual arguments and check that eager Fortran evaluation preserves
# the supported R argument semantics, including optional arguments.

# Known limitation: optional-argument use and initialization analysis below
# recognizes is.null by name, without resolving shadowed local bindings.
# Support for shadowed predicates and additional short-circuit idioms is deferred.
optional_arg_used <- function(expr, nm) {
  if (is.symbol(expr)) {
    return(identical(as.character(expr), nm))
  }

  if (!is.call(expr)) {
    return(FALSE)
  }

  if (
    is_call(expr, quote(is.null)) &&
      length(expr) == 2L &&
      is.symbol(expr[[2L]]) &&
      identical(as.character(expr[[2L]]), nm)
  ) {
    return(FALSE)
  }

  if (
    is_call(expr, quote(`!`)) &&
      length(expr) == 2L &&
      is_call(expr[[2L]], quote(is.null)) &&
      length(expr[[2L]]) == 2L &&
      is.symbol(expr[[2L]][[2L]]) &&
      identical(as.character(expr[[2L]][[2L]]), nm)
  ) {
    return(FALSE)
  }

  if (is_call(expr, quote(`{`))) {
    return(any(map_lgl(as.list(expr)[-1L], optional_arg_used, nm = nm)))
  }

  if (is_call(expr, quote(`if`))) {
    if (optional_arg_used(expr[[2L]], nm = nm)) {
      return(TRUE)
    }
    if (optional_arg_used(expr[[3L]], nm = nm)) {
      return(TRUE)
    }
    if (length(expr) == 4L && optional_arg_used(expr[[4L]], nm = nm)) {
      return(TRUE)
    }
    return(FALSE)
  }

  if (
    is_call(expr, quote(`<-`)) ||
      is_call(expr, quote(`=`)) ||
      is_call(expr, quote(`<<-`))
  ) {
    return(optional_arg_used(expr[[3L]], nm = nm))
  }

  any(map_lgl(as.list(expr)[-1L], optional_arg_used, nm = nm))
}

optional_arg_assigned <- function(expr, nm) {
  if (!is.call(expr)) {
    return(FALSE)
  }

  if (
    is_call(expr, quote(`<-`)) ||
      is_call(expr, quote(`=`)) ||
      is_call(expr, quote(`<<-`))
  ) {
    lhs <- expr[[2L]]
    if (is.symbol(lhs) && identical(as.character(lhs), nm)) {
      return(TRUE)
    }
    return(optional_arg_assigned(expr[[3L]], nm = nm))
  }

  if (is_call(expr, quote(`{`))) {
    return(any(map_lgl(as.list(expr)[-1L], optional_arg_assigned, nm = nm)))
  }

  if (is_call(expr, quote(`if`))) {
    if (optional_arg_assigned(expr[[2L]], nm = nm)) {
      return(TRUE)
    }
    if (optional_arg_assigned(expr[[3L]], nm = nm)) {
      return(TRUE)
    }
    if (length(expr) == 4L && optional_arg_assigned(expr[[4L]], nm = nm)) {
      return(TRUE)
    }
    return(FALSE)
  }

  any(map_lgl(as.list(expr)[-1L], optional_arg_assigned, nm = nm))
}

optional_arg_missing_init <- function(expr, nm) {
  if (!is.call(expr)) {
    return(FALSE)
  }

  if (is_call(expr, quote(`{`))) {
    return(any(map_lgl(as.list(expr)[-1L], optional_arg_missing_init, nm = nm)))
  }

  if (is_call(expr, quote(`if`))) {
    cond <- expr[[2L]]
    then_branch <- expr[[3L]]
    else_branch <- if (length(expr) == 4L) expr[[4L]] else NULL

    if (
      is_call(cond, quote(is.null)) &&
        length(cond) == 2L &&
        is.symbol(cond[[2L]]) &&
        identical(as.character(cond[[2L]]), nm)
    ) {
      if (optional_arg_assigned(then_branch, nm = nm)) return(TRUE)
    }

    if (
      is_call(cond, quote(`!`)) &&
        length(cond) == 2L &&
        is_call(cond[[2L]], quote(is.null)) &&
        length(cond[[2L]]) == 2L &&
        is.symbol(cond[[2L]][[2L]]) &&
        identical(as.character(cond[[2L]][[2L]]), nm)
    ) {
      if (
        !is.null(else_branch) &&
          optional_arg_assigned(else_branch, nm = nm)
      ) {
        return(TRUE)
      }
    }

    if (optional_arg_missing_init(then_branch, nm = nm)) {
      return(TRUE)
    }
    if (
      !is.null(else_branch) &&
        optional_arg_missing_init(else_branch, nm = nm)
    ) {
      return(TRUE)
    }
    return(FALSE)
  }

  FALSE
}

optional_arg_assigned_before_use <- function(stmts, nm) {
  stopifnot(is.list(stmts), is_string(nm))
  assigned <- FALSE

  scan_expr <- function(expr, assigned) {
    if (is_call(expr, quote(`{`))) {
      for (stmt in as.list(expr)[-1L]) {
        res <- scan_expr(stmt, assigned)
        if (res$used_before) {
          return(res)
        }
        assigned <- res$assigned
      }
      return(list(assigned = assigned, used_before = FALSE))
    }

    if (
      is_call(expr, quote(`<-`)) ||
        is_call(expr, quote(`=`)) ||
        is_call(expr, quote(`<<-`))
    ) {
      lhs <- expr[[2L]]
      if (is.symbol(lhs) && identical(as.character(lhs), nm)) {
        return(list(assigned = TRUE, used_before = FALSE))
      }
    }

    if (optional_arg_used(expr, nm = nm)) {
      return(list(assigned = assigned, used_before = !assigned))
    }

    list(assigned = assigned, used_before = FALSE)
  }

  for (stmt in stmts) {
    res <- scan_expr(stmt, assigned)
    if (res$used_before) {
      return(FALSE)
    }
    assigned <- res$assigned
  }

  assigned
}

closure_formal_vars <- function(args_f, formal_names) {
  stopifnot(is.list(args_f), is.character(formal_names))
  if (!length(formal_names)) {
    return(setNames(list(), character()))
  }
  if (length(args_f) != length(formal_names)) {
    stop("internal error: argument values do not match closure formals")
  }
  fortran_names <- map_chr(formal_names, fortranize_name)
  dup <- duplicated(tolower(fortran_names)) |
    duplicated(tolower(fortran_names), fromLast = TRUE)
  if (any(dup)) {
    dup_map <- paste0(formal_names[dup], " -> ", fortran_names[dup])
    stop(
      "local closure arguments map to the same Fortran name: ",
      str_flatten_commas(dup_map),
      call. = FALSE
    )
  }
  fortran_by_r <- setNames(fortran_names, formal_names)
  names(args_f) <- formal_names
  formal_vars <- imap(args_f, function(f, nm) {
    fortran_name <- fortran_by_r[[nm]]
    if (is.null(f)) {
      return(Variable(name = fortran_name, r_name = nm))
    }
    stopifnot(inherits(f, Fortran), inherits(f@value, Variable))
    Variable(
      mode = f@value@mode,
      dims = f@value@dims,
      name = fortran_name,
      r_name = nm
    )
  })
  names(formal_vars) <- formal_names
  formal_vars
}

# These additional expressions are safe to evaluate before entering a local
# procedure. Domain-sensitive operations need a local proof; unknown calls,
# subscripts, RNG, optional arguments, and emitted runtime guards stay excluded.
closure_argument_is_pure <- function(e, scope) {
  if (!is.call(e)) {
    return(r2f_expression_is_pure(e, scope))
  }
  if (!is.symbol(e[[1L]])) {
    return(FALSE)
  }
  op <- as.character(e[[1L]])
  if (inherits(get0(op, scope), LocalClosure)) {
    return(FALSE)
  }
  args <- as.list(e)[-1L]
  allowed <- op %in%
    r2f_pure_operators ||
    (op == "/" && length(args) == 2L) ||
    (op %in%
      c("length", "floor", "ceiling", "trunc", "as.double") &&
      length(args) == 1L) ||
    (op %in% c("sum", "prod") && length(args) > 0L)

  if (op == "sqrt" && length(args) == 1L) {
    value <- unwrap_parens(args[[1L]])
    allowed <- (is.numeric(value) &&
      length(value) == 1L &&
      is.finite(value) &&
      value >= 0) ||
      (is_call(value, "abs") &&
        length(value) == 2L &&
        !inherits(get0("abs", scope), LocalClosure))
  } else if (op %in% c("nrow", "ncol") && length(args) == 1L) {
    value <- unwrap_parens(args[[1L]])
    var <- if (is.symbol(value)) get0(as.character(value), scope) else NULL
    allowed <- inherits(var, Variable) && var@rank >= 2L
  }

  allowed && all(map_lgl(args, closure_argument_is_pure, scope = scope))
}

check_closure_argument_timing <- function(call_info, proc) {
  for (nm in call_info$default_names) {
    reads <- names(call_info$arg_bindings[[nm]])
    for (name in intersect(reads, proc$local_bindings)) {
      stop(
        "local closure default argument `",
        nm,
        "` reads `",
        name,
        "`, which is assigned in the callee; supply it explicitly",
        call. = FALSE
      )
    }
  }
  for (nm in names(call_info$arg_bindings)) {
    if (!is.call(call_info$args_expr[[nm]])) {
      next
    }
    bindings <- call_info$arg_bindings[[nm]]
    for (name in names(bindings)) {
      if (has_binding(proc$host_writes, bindings[[name]])) {
        stop(
          "local closure argument `",
          nm,
          "` reads `",
          name,
          "`, which the callee may modify before forcing the argument; ",
          "evaluate the argument in a separate statement",
          call. = FALSE
        )
      }
    }
  }
  invisible()
}

match_closure_call_args <- function(
  call_expr,
  closure_obj,
  scope,
  ...,
  hoist
) {
  stopifnot(
    is.call(call_expr),
    inherits(closure_obj, LocalClosure),
    inherits(hoist, "environment")
  )
  fun <- closure_obj@fun
  call_expr <- match.call(fun, call_expr)
  args_expr <- as.list(call_expr)[-1L]

  formals_list <- as.list(formals(fun))
  formal_names <- names(formals_list) %||% character()
  closure_name <- closure_obj@name %||% "local closure"

  arg_names <- names(args_expr) %||% rep("", length(args_expr))
  if (any(!nzchar(arg_names))) {
    stop("internal error: local closure call has unnamed arguments")
  }

  extra <- setdiff(arg_names, formal_names)
  if (length(extra)) {
    stop(
      closure_name,
      " call has unknown argument(s): ",
      str_flatten_commas(extra),
      call. = FALSE
    )
  }

  supplied_names <- arg_names[!map_lgl(args_expr, is_missing)]
  args_aligned <- formals_list
  if (length(args_expr)) {
    args_aligned[names(args_expr)] <- args_expr
  }

  optional_args <- names(formals_list)[map_lgl(formals_list, function(x) {
    is.null(x) || identical(x, quote(NULL))
  })] %||%
    character()

  args_present <- setNames(rep(TRUE, length(formal_names)), formal_names)
  missing_args <- character()
  for (nm in formal_names) {
    default_expr <- formals_list[[nm]]
    arg_expr <- args_aligned[[nm]]
    optional_here <- nm %in% optional_args

    if (is_missing(arg_expr)) {
      if (is_missing(default_expr)) {
        missing_args <- c(missing_args, nm)
      } else if (optional_here) {
        args_present[[nm]] <- FALSE
        args_aligned[[nm]] <- quote(expr = )
      } else {
        args_aligned[[nm]] <- default_expr
      }
      next
    }

    if (
      optional_here && (is.null(arg_expr) || identical(arg_expr, quote(NULL)))
    ) {
      args_present[[nm]] <- FALSE
      args_aligned[[nm]] <- quote(expr = )
    }
  }

  if (length(missing_args)) {
    stop(
      closure_name,
      " call is missing required argument(s): ",
      str_flatten_commas(missing_args),
      call. = FALSE
    )
  }

  args_expr <- args_aligned
  args_scopes <- setNames(
    lapply(formal_names, function(nm) {
      if (nm %in% supplied_names) scope else closure_obj@definition_scope
    }),
    formal_names
  )

  # Local closures lower to Fortran procedures, so they cannot reproduce R's
  # lazy promise forcing for effectful or trapping actual expressions. Keep
  # that boundary explicit instead of choosing an observably wrong order.
  present_names <- formal_names[args_present]
  pure_args <- map_lgl(present_names, function(nm) {
    # Supplied arguments belong to the caller. Defaults belong to the callee
    # and can refer to its other formals, so do not extend their lowering here.
    classify <- if (nm %in% supplied_names) {
      closure_argument_is_pure
    } else {
      r2f_expression_is_pure
    }
    classify(args_expr[[nm]], args_scopes[[nm]])
  })
  promise_error <- paste0(
    closure_name,
    " call: local closure calls only support pure argument expressions"
  )
  if (any(!pure_args)) {
    stop(promise_error, call. = FALSE)
  }

  # Only pure expressions reach here. Resolve each argument's dependencies
  # once in its lexical scope for promise timing, forwarding and output reuse.
  arg_bindings <- imap(args_expr[present_names], function(expr, nm) {
    lookup <- args_scopes[[nm]]
    reads <- all.vars(expr, functions = FALSE)
    setNames(
      lapply(reads, function(name) {
        if (inherits(get0(name, lookup), Variable)) {
          scope_variable_binding(name, lookup)
        }
      }),
      reads
    )
  })

  default_names <- setdiff(present_names, supplied_names)
  for (nm in default_names) {
    reads <- names(arg_bindings[[nm]])
    if (any(reads %in% formal_names)) {
      stop(
        "local closure default argument `",
        nm,
        "` depends on callee formals; supply it explicitly",
        call. = FALSE
      )
    }
    for (name in reads) {
      var <- get0(name, args_scopes[[nm]])
      if (
        inherits(var, Variable) &&
          !identical(
            arg_bindings[[nm]][[name]],
            scope_fortran_binding(var@name, scope)
          )
      ) {
        stop(
          "local closure default argument `",
          nm,
          "` cannot access `",
          name,
          "` from the calling procedure; supply it explicitly",
          call. = FALSE
        )
      }
    }
  }

  args_f <- lapply(formal_names, function(nm) {
    if (!isTRUE(args_present[[nm]])) {
      return(NULL)
    }
    lower_r2f_operand_in_order(
      args_expr[[nm]],
      args_scopes[[nm]],
      ...,
      hoist = hoist,
      reject_runtime_guard = TRUE,
      runtime_guard_message = promise_error
    )
  })
  names(args_f) <- formal_names

  arg_ok <- map_lgl(
    args_f,
    \(arg) {
      is.null(arg) ||
        (inherits(arg@value, Variable) && !is.null(arg@value@mode))
    }
  )
  if (any(!arg_ok)) {
    bad_args <- formal_names[!arg_ok]
    stop(
      closure_name,
      " call has argument(s) without inferred types: ",
      str_flatten_commas(bad_args),
      ". Provide explicit typed values.",
      call. = FALSE
    )
  }

  formal_vars <- closure_formal_vars(args_f, formal_names)
  for (nm in present_names) {
    expr <- unwrap_parens(args_expr[[nm]])
    if (is.symbol(expr)) {
      name <- as.character(expr)
      formal_vars[[nm]]@argument_binding <- arg_bindings[[nm]][[name]]
      # Pass the binding itself. The callee converts its integer storage
      # to a logical on read. A computed logical stays a LOGICAL expression.
      var <- args_f[[nm]]@value
      if (logical_as_int(var)) {
        args_f[[nm]] <- Fortran(var@name, var)
        formal_vars[[nm]]@logical_as_int <- TRUE
      }
    }
  }

  list(
    args_expr = args_expr,
    arg_bindings = arg_bindings,
    default_names = default_names,
    args_f = args_f,
    formal_names = formal_names,
    formal_vars = formal_vars,
    optional_args = optional_args,
    args_present = args_present
  )
}
