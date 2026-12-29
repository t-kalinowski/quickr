# r2f-iterables-helpers.R
# Generic helpers for iterable sequences and for-loop iteration.

# Flatten a rank>1 value to a rank-1 vector, matching R's column-major
# drop-dims semantics for as.double()/as.integer()/as.vector() and
# matrix arguments to c(). Scalars and rank-1 values pass through
# unchanged; singleton arrays become scalar expressions. The canonical
# `reshape(source, [len])` spelling lives here
# so every flatten site shares it; the output length is
# value_length_expr(x@value) (NA -> a runtime size() query). The output
# mode is x's own mode -- callers cast before flattening if they want a
# different one.
# Used by: r2f-coercions.R, r2f-constructors.R
flatten_to_vector <- function(x, scope, hoist) {
  stopifnot(inherits(x, Fortran))
  if (passes_as_scalar(x@value) || x@value@rank <= 1L) {
    return(x)
  }
  x <- booleanize_logical_as_int(x)
  if (all(map_lgl(x@value@dims, dim_is_one))) {
    x <- hoist_unless_name(x, hoist)
    indices <- str_flatten_commas(rep("1", x@value@rank))
    return(Fortran(
      glue("{x}({indices})"),
      Variable(x@value@mode, list(1L))
    ))
  }
  len_expr <- known_dims_product(x@value@dims)
  if (is.na(len_expr)) {
    len_expr <- value_length_expr(x@value)
  }
  # Deferred-shape locals have self-size placeholders, not size dummies.
  if (!dim_guard_spellable(len_expr, scope)) {
    len_expr <- NA_integer_
  }
  len_str <- if (is_scalar_na(len_expr)) {
    glue("size({x})")
  } else {
    # dims2f() returns "" for a scalar "1", but we need a literal length.
    out <- dims2f(list(len_expr), scope)
    if (!nzchar(out)) "1" else out
  }
  out_val <- Variable(
    x@value@mode,
    list(if (is_scalar_na(len_expr)) NA else len_expr)
  )
  Fortran(glue("reshape({x}, [{len_str}])"), out_val)
}

# A deferred local supplies its iteration count after allocation. Both
# the loop and any callback output must use the stored length.
iterable_storage_view <- function(value) {
  if (!value@is_external && has_self_size_dims(value)) {
    storage_dimension_view(value, at_use = TRUE)
  } else {
    value
  }
}

# Compute the length expression for a Variable value.
# Used by: seq_like_r2f(), compile_sapply_assignment()
value_length_expr <- function(value) {
  stopifnot(inherits(value, Variable))
  if (passes_as_scalar(value)) {
    return(1L)
  }
  dims <- value@dims
  if (is.null(dims) || any(map_lgl(dims, is_scalar_na))) {
    return(NA_integer_)
  }
  if (value@rank == 1L) {
    return(dims[[1L]])
  }
  reduce(dims, \(d1, d2) call("*", d1, d2))
}

# Arithmetic can use different temporaries on each evaluation. Only RNG
# and calls to local functions can produce different indices here.
seq_bound_is_repeatable <- function(x, scope) {
  if (!is.call(x)) {
    return(TRUE)
  }
  op <- unwrap_parens(x[[1L]])
  if (
    !is.symbol(op) ||
      identical(op, quote(runif)) ||
      !is.null(resolve_local_closure(op, scope))
  ) {
    return(FALSE)
  }
  all(map_lgl(as.list(x)[-1L], seq_bound_is_repeatable, scope = scope))
}

# Compute the length expression for a seq-like construct.
# Used by: r2f-sequences.R
seq_like_length_expr <- function(from, to, by = NULL, scope) {
  if (is.null(from) || is.null(to) || is_missing(from) || is_missing(to)) {
    return(NA_integer_)
  }
  if (identical(unwrap_parens(from), unwrap_parens(to))) {
    return(if (seq_bound_is_repeatable(from, scope)) 1L else NA_integer_)
  }

  if (
    is_scalar_integerish(from) &&
      is_scalar_integerish(to) &&
      (is.null(by) || is_scalar_integerish(by)) # symbolic by: length needs it
  ) {
    from_val <- as.integer(from)
    to_val <- as.integer(to)
    delta <- to_val - from_val

    if (delta == 0L) {
      return(1L)
    }

    if (!is.null(by) && is_scalar_integerish(by)) {
      by_val <- as.integer(by)
      if (by_val == 0L) {
        stop("invalid '(to - from)/by'", call. = FALSE)
      }
      if (sign(delta) != sign(by_val)) {
        stop("wrong sign in 'by' argument", call. = FALSE)
      }
      return(abs(delta %/% by_val) + 1L)
    }

    return(abs(delta) + 1L)
  }

  len <- if (is.null(by)) {
    call("+", call("abs", call("-", to, from)), 1L)
  } else {
    call("quickr_seq_length", from, to, by)
  }
  # The wrapper sees the original arguments. A reassigned bound can
  # only size a local array, via Fortran assignment.
  for (name in all.vars(len)) {
    var <- get0(name, scope)
    if (
      inherits(var, Variable) &&
        var@is_arg &&
        var@modified &&
        passes_as_scalar(var)
    ) {
      return(NA_integer_)
    }
  }
  len
}

seq_like_step_needs_runtime_check <- function(info) {
  !is.null(info$by) &&
    !(is_scalar_integerish(info$from) &&
      is_scalar_integerish(info$to) &&
      is_scalar_integerish(info$by))
}

emit_seq_step_runtime_checks <- function(from, to, by, hoist, scope) {
  stopifnot(
    inherits(from, Fortran),
    inherits(to, Fortran),
    inherits(by, Fortran),
    inherits(hoist, "environment"),
    inherits(scope, "quickr_scope")
  )
  emit_quickr_error_if(
    glue("({from} /= {to}) .and. ({by} == 0_c_int)"),
    "invalid '(to - from)/by'",
    hoist,
    scope
  )
  emit_quickr_error_if(
    glue(
      "(({to} > {from}) .and. ({by} < 0_c_int)) .or. ",
      "(({to} < {from}) .and. ({by} > 0_c_int))"
    ),
    "wrong sign in 'by' argument",
    hoist,
    scope
  )
}

# Parse a seq-like call into its components.
# Used by: seq_like_r2f()
seq_like_parse <- function(name, args, scope) {
  stopifnot(is_string(name))
  switch(
    name,
    `:` = {
      args <- whole_doubles_to_ints(args)
      from <- args[[1L]]
      to <- args[[2L]]
      len_expr <- seq_like_length_expr(from, to, scope = scope)
      list(
        kind = ":",
        from = from,
        to = to,
        by = NULL,
        len_expr = len_expr
      )
    },
    seq = {
      call_expr <- as.call(c(as.symbol("seq"), args))
      seq_call <- match.call(seq.default, call_expr)
      seq_call <- whole_doubles_to_ints(seq_call)

      if (!is.null(seq_call$length.out) && !is_missing(seq_call$length.out)) {
        stop("seq(length.out=, along.with=) not implemented yet")
      }
      if (!is.null(seq_call$along.with) && !is_missing(seq_call$along.with)) {
        stop("seq(length.out=, along.with=) not implemented yet")
      }

      from <- seq_call$from
      to <- seq_call$to
      by <- seq_call$by

      if (is.null(from) || is.null(to)) {
        stop("seq() requires both `from` and `to`", call. = FALSE)
      }

      len_expr <- seq_like_length_expr(from, to, by, scope)
      if (identical(unwrap_parens(by), 0L)) {
        if (!identical(len_expr, 1L)) {
          stop("invalid '(to - from)/by'", call. = FALSE)
        }
        by <- NULL
      }

      list(
        kind = "seq",
        from = from,
        to = to,
        by = by,
        len_expr = len_expr
      )
    },
    seq_len = {
      stopifnot(length(args) == 1L)
      n_expr <- whole_doubles_to_ints(args[[1L]])
      list(kind = "seq_len", n = n_expr)
    },
    seq_along = {
      stopifnot(length(args) == 1L)
      list(kind = "seq_along", arg = args[[1L]])
    },
    stop("unsupported iterable: ", name, call. = FALSE)
  )
}

# Translate a seq-like call to Fortran.
# Used by: r2f-sequences.R
seq_like_r2f <- function(name, args, scope, ..., hoist, use) {
  reversed <- use == "reverse_loop"
  loop <- use %in% c("loop", "reverse_loop")
  info <- seq_like_parse(name, args, scope)
  kind <- info$kind
  len_expr <- info$len_expr %||% NA_integer_

  state <- switch(
    kind,
    `:` = ,
    seq = {
      bounds <- list(info$from, info$to)
      if (!is.null(info$by)) {
        bounds[[3L]] <- info$by
      }
      values <- lower_operands_in_order(bounds, scope, ..., hoist = hoist)
      from <- values[[1L]]
      to <- values[[2L]]
      by <- if (is.null(info$by)) {
        Fortran(glue("sign(1, {to}-{from})"), Variable("integer"))
      } else {
        values[[3L]]
      }

      if (
        kind == "seq" &&
          (from@value@mode != "integer" ||
            to@value@mode != "integer" ||
            by@value@mode != "integer")
      ) {
        stop("non-integer seq()'s not implemented yet.")
      }

      if (kind == "seq" && reversed) {
        if (!passes_as_scalar(from@value) || !passes_as_scalar(to@value)) {
          stop("seq() iterable bounds must be scalars")
        }
        if (!passes_as_scalar(by@value)) {
          stop("seq() iterable step must be a scalar")
        }
      }

      list(
        from = from,
        to = to,
        by = by,
        len_expr = len_expr,
        omit_step = FALSE
      )
    },
    seq_len = {
      n <- r2f(info$n, scope, ..., hoist = hoist)
      if (n@value@mode != "integer" || !passes_as_scalar(n@value)) {
        stop("seq_len() expects an integer scalar")
      }
      len_expr <- r2size(info$n, scope, sequence = TRUE)
      if (is_scalar_na(len_expr)) {
        len_expr <- NA_integer_
      }
      list(
        from = Fortran("1", Variable("integer")),
        to = n,
        by = Fortran("1", Variable("integer")),
        len_expr = len_expr,
        omit_step = !reversed
      )
    },
    seq_along = {
      x <- lower_shape_operand(info$arg, scope, ..., hoist = hoist)
      if (is.null(x@value)) {
        stop("seq_along() argument must have a value")
      }
      source <- iterable_storage_view(x@value)
      len_expr <- defuse_numeric_literals(value_length_expr(source))
      end <- if (passes_as_scalar(x@value)) {
        "1"
      } else {
        glue("size({x})")
      }
      list(
        from = Fortran("1", Variable("integer")),
        to = Fortran(end, Variable("integer")),
        by = Fortran("1", Variable("integer")),
        len_expr = len_expr,
        omit_step = !reversed
      )
    },
    stop("unsupported iterable: ", kind, call. = FALSE)
  )
  from <- state$from
  to <- state$to
  by <- state$by
  len_expr <- state$len_expr
  omit_step <- state$omit_step

  check_step_at_runtime <- kind == "seq" &&
    seq_like_step_needs_runtime_check(info)
  if (check_step_at_runtime && use != "index") {
    emit_seq_step_runtime_checks(
      from,
      to,
      by,
      hoist = hoist,
      scope = scope
    )
  }
  if (check_step_at_runtime) {
    by <- Fortran(
      glue("merge(int({by}, kind=c_int), 1_c_int, {from} /= {to})"),
      Variable("integer")
    )
  }

  if (is.null(len_expr) || is_scalar_na(len_expr)) {
    len_expr <- NA_integer_
  }
  if (!loop && use != "index" && dim_is_one(len_expr)) {
    # Keep a vector for assignment and a scalar for reads that drop
    # the axis. A literal 1 in a declaration denotes scalar storage.
    idx <- as.character(cast_subscript_to_integer(from))
    val <- Variable("integer", list(call("+", 0L, 1L)))
    return(Fortran(glue("[{idx}]"), val, scalar_index = idx))
  }
  val <- Variable("integer", list(len_expr))

  if (reversed) {
    last <- glue("{from} + (({to} - {from}) / {by}) * {by}")
    start <- last
    end <- from
    step <- glue("(-{by})")
    omit_step <- FALSE
  } else {
    start <- from
    end <- to
    step <- by
  }

  if (loop) {
    fr <- if (omit_step) {
      glue("{start}, {end}")
    } else {
      glue("{start}, {end}, {step}")
    }
  } else if (use == "index") {
    # Validate statically-known unsupported bounds and seq() step semantics.
    # Dynamically computed array bounds remain the caller's responsibility.
    if (kind %in% c(":", "seq")) {
      check_subscript_range_bounds(
        info,
        from,
        to,
        by_f = by,
        hoist = hoist,
        scope = scope
      )
    }
    bounds <- list(start, end)
    if (!omit_step) {
      bounds[[3L]] <- step
    }
    return(subscript_section(bounds, val))
  } else {
    i <- scope_unique_var(scope, "integer")
    fr <- if (omit_step) {
      glue("[ ({i}, {i} = {start}, {end}) ]")
    } else {
      glue("[ ({i}, {i} = {start}, {end}, {step}) ]")
    }
  }

  Fortran(fr, val)
}

# Validate an x[a:b] / x[seq(a, b, by)] index range where doing so has no
# general bounds-checking cost. Statically bad literal bounds are compile
# errors. Dynamic bounds are trusted, consistently with symbolic scalar and
# vector subscripts. An explicit seq() step is handled below (literal-only,
# plus a runtime wrong-sign check required by seq() semantics).
# Used by: seq_like_r2f() (subscript context)
check_subscript_range_bounds <- function(info, from, to, by_f, hoist, scope) {
  lit <- function(e) {
    e <- unwrap_parens(e)
    if (is_scalar_integerish(e)) as.integer(e) else NA_integer_
  }
  from_lit <- lit(info$from)
  to_lit <- lit(info$to)
  by_lit <- if (is.null(info$by)) 1L else lit(info$by)

  bounds_msg <- "index ranges in x[a:b] must have bounds >= 1"
  if (isTRUE(from_lit < 1L) || isTRUE(to_lit < 1L)) {
    stop(
      bounds_msg,
      ": ",
      deparse1(info$from),
      ", ",
      deparse1(info$to),
      call. = FALSE
    )
  }

  emit <- function(condition, message) {
    if (is.null(hoist)) {
      stop(
        "cannot emit a runtime subscript-range guard here; ",
        "use literal bounds >= 1 in x[a:b]",
        call. = FALSE
      )
    }
    emit_quickr_error_if(condition, message, hoist, scope)
  }

  # Explicit seq() step. When the endpoints differ, the result length divides
  # by the step, and that length is evaluated in the C bridge *before* any
  # Fortran guard can run (a zero step would be a division-by-zero crash
  # there), so a non-literal step is a compile error, not a guard. With a
  # literal step and symbolic bounds, R errors when the step's sign opposes
  # the direction -- the emitted section would be zero-length while the
  # claimed length is not; that case is checkable at runtime. All-literal
  # ranges were already validated by seq_like_length_expr() at compile time.
  if (!is.null(info$by) && !identical(info$len_expr, 1L)) {
    if (is.na(by_lit)) {
      stop(
        "seq() in x[...] requires a literal `by` step ",
        "(the result length depends on it): by = ",
        deparse1(info$by),
        call. = FALSE
      )
    }
    if (is.na(from_lit) || is.na(to_lit)) {
      emit(
        glue(
          "(({to} /= {from}) .and. (sign(1_c_int, {by_f}) /= sign(1_c_int, {to} - {from})))"
        ),
        "wrong sign in 'by' argument in x[seq(a, b, by)]"
      )
    }
  }
  invisible(NULL)
}

# Resolve the source before binding the loop variable. A builtin range
# supplies bounds. A local call supplies values, even when named seq_len.
resolve_for_source <- function(original, scope) {
  source <- unwrap_parens(original)
  reverse <- FALSE
  while (is_builtin_call(source, "rev", scope) && length(source) == 2L) {
    reverse <- !reverse
    source <- unwrap_parens(source[[2L]])
  }
  ranges <- c(":", "seq", "seq_len", "seq_along")
  kind <- if (is_builtin_call(source, ranges, scope)) {
    as.character(source[[1L]])
  } else {
    "values"
  }
  list(source = source, reverse = reverse, kind = kind)
}

lower_for_source <- function(original, scope, ..., hoist) {
  .[source, reverse, kind] <- resolve_for_source(original, scope)
  if (kind != "values") {
    bounds <- r2f(
      source,
      scope,
      ...,
      hoist = hoist,
      use = if (reverse) "reverse_loop" else "loop"
    )
    return(list(bounds = bounds))
  }

  if (is.symbol(source)) {
    name <- as.character(source)
    values <- hoist$read_variable(name, scope)
    if (!inherits(values, Variable)) {
      stop("could not resolve iterable in for(): ", name, call. = FALSE)
    }
    if (is.null(values@mode)) {
      stop("could not infer iterable type in for(): ", name, call. = FALSE)
    }
  } else {
    callee <- if (is.call(source)) unwrap_parens(source[[1L]])
    if (!is.symbol(callee) || is.null(resolve_local_closure(callee, scope))) {
      stop(
        "unsupported iterable in for(): ",
        deparse1(original),
        "\nSupported: a symbol, a local call, `a:b`, `seq(from, to, by)`, `seq_len(n)`, `seq_along(x)`.",
        call. = FALSE
      )
    }
    values <- r2f(source, scope, ..., hoist = hoist)@value
  }
  list(values = values, reverse = reverse)
}
