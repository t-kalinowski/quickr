# Lower the destination of a subscript assignment. The read and write
# paths share index lowering and validation in r2f-subscript.R.

compile_subset_designator <- function(base_var, idxs, idx_args, scope, drop) {
  base_name <- base_var@name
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
      logical1 = logical_subscript_positions(subscript, scope),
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

  base <- subset_call[[2L]]
  if (!is.symbol(base)) {
    if (target == "host") {
      stop("only superassignment to x[...] is supported")
    }
    stop("assignment targets must be symbols, found: ", deparse1(base))
  }
  name <- as.character(base)
  host <- target == "host"
  lookup <- if (host) scope_root(scope) else scope
  original <- if (host) {
    resolve_superassign_target(name, scope)
  } else {
    get0(name, scope)
  }
  if (!inherits(original, Variable)) {
    stop("could not resolve symbol: ", name)
  }

  idx_args <- as.list(subset_call)[-c(1L, 2L)]
  drop <- idx_args$drop %||% TRUE
  idx_args$drop <- NULL
  if (host && !isTRUE(drop)) {
    stop("drop = FALSE not supported for superassignment")
  }

  # Use the same section syntax and evaluation order as a read. The
  # original binding remains visible until the indices have been evaluated.
  .[array, indices] <- lower_subscript_args(
    base,
    idx_args,
    scope,
    ...,
    hoist = hoist,
    target_scope = lookup
  )
  storage <- array@value
  pre <- post <- NULL
  if (!host && !exists(name, scope, inherits = FALSE)) {
    shadow <- Variable(
      mode = storage@mode,
      dims = storage@dims,
      r_name = name,
      name = make_shadow_fortran_name(scope, fortranize_name(name)),
      logical_as_int = logical_as_int(storage)
    )
    pre <- glue("{shadow@name} = {storage@name}")
    storage <- original <- shadow
  } else if (!identical(storage@name, original@name)) {
    # A subscript overwrote the original. Finish the replacement in the
    # saved array before publishing it, including for host assignments.
    post <- glue("{original@name} = {storage@name}")
  }

  if (!host) {
    # The C bridge copies modified inputs to preserve the caller's value.
    original@modified <- TRUE
    scope[[name]] <- original
  }
  lhs <- compile_subset_designator(storage, indices, idx_args, scope, drop)
  list(pre = pre, lhs = lhs, post = post, target = original)
}
