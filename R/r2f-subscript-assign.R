# Lower the destination of a subscript assignment. The read and write
# paths share index lowering and validation in r2f-subscript.R.

compile_subset_designator <- function(
  base_var,
  base_name,
  idx_args,
  scope,
  ...,
  hoist = NULL,
  drop = TRUE,
  allow_logical_vector_subscripts = FALSE
) {
  stopifnot(
    inherits(base_var, Variable),
    is_string(base_name),
    inherits(scope, "quickr_scope"),
    is_bool(drop),
    is_bool(allow_logical_vector_subscripts)
  )

  # Same validation as the read-side `[` handler: assignment subscripts
  # would otherwise lower R's exclusion/zero/out-of-range subscripts into
  # silent out-of-bounds Fortran writes.
  check_subscript_exprs(base_var, idx_args)

  idxs <- lower_subscript_args(
    idx_args,
    base_var@dims,
    scope,
    ...,
    hoist = hoist
  )

  if (subscript_is_scalar_noop(base_var, idxs)) {
    return(base_name)
  }

  # R-style linear indexing for rank>1 arrays: x[i]
  if (
    length(idxs) == 1 &&
      idxs[[1]]@value@mode == "integer" &&
      passes_as_scalar(idxs[[1]]@value) &&
      base_var@rank > 1
  ) {
    subs <- linear_subscripts_from_1d(base_name, base_var@rank, idxs[[1]])
    return(as.character(glue("{base_name}({str_flatten_commas(subs)})")))
  }

  if (length(idxs) != base_var@rank) {
    stop(
      "number of args to x[...] must match the rank of x, received:",
      deparse1(as.call(c(quote(`[`), idx_args)))
    )
  }

  idxs <- imap(idxs, function(subscript, i) {
    switch(
      paste0(subscript@value@mode, subscript@value@rank),
      logical0 = {
        Fortran(":", Variable("integer", base_var@dims[[i]]))
      },
      logical1 = {
        if (!allow_logical_vector_subscripts) {
          stop("logical subscript vectors are not supported for assignment")
        }

        logical_subscript_positions(subscript, scope)
      },
      integer0 = {
        if (drop) {
          subscript
        } else {
          Fortran(glue("{subscript}:{subscript}"), Variable("integer", 1))
        }
      },
      integer1 = {
        subscript
      },
      stop(
        "all args to x[...] must be logical or integer of rank 0 or 1",
        deparse1(as.call(c(quote(`[`), idx_args)))
      )
    )
  })

  as.character(glue("{base_name}({str_flatten_commas(idxs)})"))
}

compile_subscript_lhs <- function(
  subset_call,
  scope,
  ...,
  hoist = NULL,
  target = c("local", "host")
) {
  stopifnot(is_call(subset_call, quote(`[`)))
  target <- match.arg(target)

  if (target == "local") {
    base <- subset_call[[2L]]
    if (!is.symbol(base)) {
      stop("assignment targets must be symbols, found: ", deparse1(base))
    }
    base_name <- as.character(base)

    pre <- NULL

    if (scope_is_closure(scope)) {
      local_base <- get0(base_name, scope, inherits = FALSE)
      if (is.null(local_base) || !inherits(local_base, Variable)) {
        parent_base <- hoist$read_variable(base_name, scope)
        if (!inherits(parent_base, Variable)) {
          stop("could not resolve symbol: ", base_name)
        }

        shadow <- Variable(mode = parent_base@mode, dims = parent_base@dims)
        shadow@r_name <- base_name
        shadow@name <- make_shadow_fortran_name(
          scope,
          fortranize_name(base_name)
        )
        if (logical_as_int(parent_base)) {
          shadow@logical_as_int <- TRUE
        }
        scope[[base_name]] <- shadow

        pre <- glue("{shadow@name} = {parent_base@name}")
      }
    }

    base_var <- get0(base_name, scope)
    if (!inherits(base_var, Variable)) {
      stop("could not resolve symbol: ", base_name)
    }
    # Element replacement modifies the binding just like whole-array assignment.
    # The C bridge uses this flag to preserve the caller's input.
    base_var@modified <- TRUE
    scope[[base_name]] <- base_var

    idx_args <- as.list(subset_call)[-1L]
    idx_args <- idx_args[-1L]
    drop <- idx_args$drop %||% TRUE
    idx_args$drop <- NULL

    # When compiling subscripts for assignment, force iterable indices like `i:i`
    # to render as Fortran triplets (i:i) rather than value sequences.
    dots <- list(...)
    dots$calls <- c(dots$calls %||% character(), "[")

    designator <- do.call(
      compile_subset_designator,
      c(
        list(
          base_var = base_var,
          base_name = base_var@name,
          idx_args = idx_args,
          scope = scope,
          hoist = hoist,
          drop = drop,
          allow_logical_vector_subscripts = TRUE
        ),
        dots
      )
    )

    return(list(pre = pre, lhs = Fortran(designator)))
  }

  if (is.null(scope) || !identical(scope_kind(scope), "closure")) {
    stop("host-target subset compilation is only valid inside local closures")
  }

  base <- subset_call[[2L]]
  if (!is.symbol(base)) {
    stop("only superassignment to x[...] is supported")
  }
  name <- as.character(base)

  host_var <- resolve_superassign_target(name, scope)

  idx_args <- as.list(subset_call)[-1L]
  idx_args <- idx_args[-1L]
  drop <- idx_args$drop %||% TRUE
  idx_args$drop <- NULL
  if (!isTRUE(drop)) {
    stop("drop = FALSE not supported for superassignment")
  }

  designator <- compile_subset_designator(
    base_var = host_var,
    base_name = host_var@name,
    idx_args = idx_args,
    scope = scope,
    ...,
    hoist = hoist,
    drop = drop,
    allow_logical_vector_subscripts = TRUE
  )

  list(pre = NULL, lhs = Fortran(designator))
}
