# r2f-subscript.R
# Handlers for subscripting operations: [

# --- Shared subscript lowering ---
# Both the `[` handler and compile_subset_designator() in
# r2f-subscript-assign.R lower subscripts with these helpers.

# Fortran subscripts must be integers; coerce a double subscript
# expression with a c_ptrdiff_t cast. (Not cast_to_mode(), which refuses
# narrowing casts by design.)
cast_subscript_to_integer <- function(sub) {
  if (sub@value@mode == "double") {
    Fortran(
      glue("int({sub}, kind=c_ptrdiff_t)"),
      Variable("integer", sub@value@dims)
    )
  } else {
    sub
  }
}

subscript_section <- function(bounds, value) {
  Fortran(str_flatten(bounds, ":"), value, section = bounds)
}

# The array is evaluated before the indices. Replacement reads the same
# array in storage form, since a saved copy may itself become the target.
lower_subscript_args <- function(
  base,
  idx_args,
  scope,
  ...,
  hoist,
  drop = FALSE,
  target_scope = NULL
) {
  idxs <- whole_doubles_to_ints(idx_args)
  lower <- function(i, h) {
    if (i == 0L) {
      value <- if (is.null(target_scope)) {
        r2f(base, scope, ..., hoist = h)
      } else {
        var <- h$read_variable(as.character(base), target_scope)
        Fortran(var@name, var)
      }
      check_subscript_exprs(value@value, idx_args, scope)
    } else if (is_missing(idxs[[i]])) {
      value <- Fortran(":")
    } else {
      value <- r2f(idxs[[i]], scope, ..., hoist = h, use = "index")
      # A singleton section drops to its first index on reads. Use the
      # translated bound here, before a later index can change it.
      if (drop && !is.null(value@section) && passes_as_scalar(value@value)) {
        value <- value@section[[1L]]
      }
    }
    list(value = value)
  }

  positions <- 0L:length(idxs)
  operands <- if (is.call(base) || any(map_lgl(idxs, is.call))) {
    lower_ordered(positions, scope, hoist, lower)
  } else {
    lapply(positions, lower, h = hoist)
  }
  array <- operands[[1L]]$value
  indices <- lapply(seq_along(idxs), function(i) {
    if (is_missing(idxs[[i]])) {
      Fortran(
        ":",
        Variable("integer", array@value@dims[[i]]),
        scalar_index = "1_c_int"
      )
    } else {
      # Save a pending double at its source precision. The designator
      # consumes a pointer-sized integer, wider than an R integer.
      cast_subscript_to_integer(operands[[i + 1L]]$value)
    }
  })
  list(array, indices)
}

# Convert a per-axis logical mask to integer positions for reads and writes.
# Recycling shorter masks across a larger axis remains unsupported.
logical_subscript_positions <- function(mask, scope) {
  mask <- booleanize_logical_as_int(mask)
  indices <- if (passes_as_scalar(mask@value)) {
    "[1_c_int]"
  } else {
    i <- scope_unique_var(scope, "integer")
    glue("[({i}, {i}=1, size({mask}))]")
  }
  Fortran(glue("pack({indices}, {mask})"), Variable("integer", NA))
}

# A valid scalar integer index into a length-one value can only select
# its one element. Index effects and static checks have already run.
# Dynamic indices have the same in-bounds precondition as for arrays.
subscript_is_scalar_noop <- function(base_value, idxs) {
  passes_as_scalar(base_value) &&
    length(idxs) == 1L &&
    idxs[[1L]]@value@mode == "integer" &&
    passes_as_scalar(idxs[[1L]]@value)
}

# Materialize the selected values in R order before a consumer reorders
# elements or an intervening write can change the data or the mask.
pack_selection <- function(x) {
  source <- if (passes_as_scalar(x@value)) glue("[{x}]") else x
  Fortran(
    glue("pack({source}, {x@mask})"),
    Variable(x@value@mode, dims = NA, logical_as_int = x@logical_as_int)
  )
}

# --- Handlers ---

r2f_handlers[["["]] <- function(
  args,
  scope,
  ...,
  request,
  hoist = NULL
) {
  # Only a subset of R's x[...] features can be translated here. `...`
  # can be:
  # - a single logical mask of the same rank as `x`: lowers to pack(),
  #   returning a rank-1 vector.
  # - a single scalar integer subscript on a rank>1 `x`: R-style linear
  #   indexing.
  # - one subscript per axis of `x`, each logical or integer of rank 0
  #   or 1 (a logical vector becomes integer positions, as R's which();
  #   double subscripts coerce to integer).

  idx_args <- args[-1]
  drop <- idx_args$drop %||% TRUE
  idx_args$drop <- NULL

  .[var, idxs] <- lower_subscript_args(
    args[[1L]],
    idx_args,
    scope,
    ...,
    hoist = hoist,
    drop = drop
  )

  if (
    length(idxs) == 1 &&
      idxs[[1]]@value@mode == "logical" &&
      idxs[[1]]@value@rank == var@value@rank
  ) {
    var@mask <- booleanize_logical_as_int(idxs[[1L]])
    if (request$use == "reduction") {
      return(var)
    }
    return(pack_selection(var))
  }

  if (subscript_is_scalar_noop(var@value, idxs)) {
    return(var)
  }

  # R-style linear indexing for rank>1 arrays: x[i]
  if (
    length(idxs) == 1 &&
      idxs[[1]]@value@mode == "integer" &&
      passes_as_scalar(idxs[[1]]@value) &&
      var@value@rank > 1
  ) {
    # Hoist array expressions before subscripting (no invalid (expr)(i)).
    if (!passes_as_scalar(var@value) && is.null(var@value@name)) {
      var <- materialize_via_hoist(
        var,
        mode = var@value@mode,
        dims = var@value@dims,
        hoist = hoist
      )
    }

    base_name <- var@value@name %||% stop("missing array name for subscripting")
    subs <- linear_subscripts_from_1d(base_name, var@value@rank, idxs[[1]])
    outval <- Variable(var@value@mode)

    if (var@value@mode == "logical" && logical_as_int(var@value)) {
      designator <- glue("{base_name}({str_flatten_commas(subs)})")
      return(Fortran(glue("({designator} /= 0)"), outval))
    }
    return(Fortran(glue("{base_name}({str_flatten_commas(subs)})"), outval))
  }

  if (length(idxs) != var@value@rank) {
    stop(
      "number of args to x[...] must match the rank of x, received:",
      deparse1(as.call(c(list(as.name("[")), args)))
    )
  }

  idxs <- imap(idxs, function(subscript, i) {
    switch(
      paste0(subscript@value@mode, subscript@value@rank),
      logical0 = {
        Fortran(":", Variable("integer", var@value@dims[[i]]))
      },
      logical1 = {
        logical_subscript_positions(subscript, scope)
      },
      integer0 = ,
      integer1 = {
        scalar <- drop || var@value@rank == 1L
        idx <- subscript@scalar_index
        if (!is.null(subscript@section) && passes_as_scalar(subscript@value)) {
          idx <- as.character(cast_subscript_to_integer(subscript@section[[
            1L
          ]]))
        }
        if (!passes_as_scalar(subscript@value)) {
          # A stored or wrapped sequence can have vector storage even
          # when its extent is a constant expression equal to one.
          if (
            !scalar ||
              !dim_is_one(defuse_numeric_literals(subscript@value@dims[[1L]]))
          ) {
            return(subscript)
          }
          idx <- idx %||% glue("{hoist_unless_name(subscript, hoist)}(1_c_int)")
        }
        if (scalar) {
          # A scalar index still selects a length-one vector when a
          # deferred vector receives x[i, drop = FALSE].
          return(Fortran(
            idx %||% as.character(subscript),
            Variable("integer", 1L)
          ))
        }
        if (is.null(idx)) {
          # Both integer literals and integer(1) arguments are Fortran scalars.
          idx <- hoist_unless_name(subscript, hoist)
          return(Fortran(glue("{idx}:{idx}"), Variable("integer", 1)))
        }
        subscript
      },
      # Doubles were already coerced to integer by lower_subscript_args().
      stop(
        "all args to x[...] must be logical or integer of rank 0 or 1",
        deparse1(as.call(c(list(as.name("[")), args)))
      )
    )
  })

  kept_axes <- which(
    !map_lgl(idxs, function(idx) drop && passes_as_scalar(idx@value))
  )
  kept <- idxs[kept_axes]
  dims <- lapply(kept, function(idx) idx@value@dims[[1L]])
  outval <- Variable(var@value@mode, dims)
  if (length(kept)) {
    # The translated section includes the stride and distinguishes
    # separate calls in the bounds by their result temporaries.
    outval@sections <- lapply(kept, function(idx) {
      if (!is.null(idx@section)) as.character(idx)
    })
  }
  if (!is.null(var@value@input_shape)) {
    outval@input_shape <- lapply(kept_axes, function(axis) {
      if (is_missing(idx_args[[axis]])) var@value@input_shape[[axis]] else NULL
    })
  }

  # Fortran does not allow subscripting arbitrary parenthesized expressions,
  # so if the base is an array expression (not a named array designator),
  # hoist it into a temporary array first.
  if (
    !passes_as_scalar(var@value) &&
      is.null(var@value@name)
  ) {
    var <- materialize_via_hoist(
      var,
      mode = var@value@mode,
      dims = var@value@dims,
      hoist = hoist
    )
  }

  # External logicals are passed as integer storage (0/1) and are "booleanized"
  # during symbol lowering as `(x/=0)`. When indexing, we must subscript the
  # underlying storage first, then convert the indexed value/section to logical.
  if (var@value@mode == "logical" && logical_as_int(var@value)) {
    base_name <- var@value@name %||% stop("missing array name for subscripting")
    designator <- glue("{base_name}({str_flatten_commas(idxs)})")
    Fortran(glue("({designator} /= 0)"), outval)
  } else {
    base_name <- var@value@name %||% stop("missing array name for subscripting")
    Fortran(glue("{base_name}({str_flatten_commas(idxs)})"), outval)
  }
}

# Reject non-positive subscripts at compile time. R's negative subscript
# means exclusion, so the result's shape depends on the subscript's value --
# not representable in quickr's static-shape model -- while the generated
# Fortran would silently read out of bounds. After cancelling paired unary
# minuses, unary minus on a subscript is exclusion syntax in R, so the form is
# rejected, not just statically-known values. Binary minus (x[n - 1]) is
# untouched.
#
# When the base's extent along the subscript's axis is statically known,
# literal values beyond it are also compile errors: R pads out-of-range
# reads with NA and grows the vector on out-of-range writes -- neither
# representable in quickr's static-shape model -- while the generated
# Fortran would silently read or write out of bounds. Literal `:` range
# endpoints are checked against the extent here too; literal lower-bound and
# seq() step validation stays in check_subscript_range_bounds(). Dynamic
# subscript bounds remain the caller's responsibility.
check_subscript_expr <- function(e, extent = NULL) {
  e <- unwrap_parens(e)
  while (is_call(e, quote(`-`)) && length(e) == 2L) {
    inner <- unwrap_parens(e[[2L]])
    if (
      is.numeric(inner) &&
        length(inner) == 1L &&
        !is.na(inner) &&
        is.finite(inner) &&
        inner < 0
    ) {
      e <- -inner
      next
    }
    if (!is_call(inner, quote(`-`)) || length(inner) != 2L) {
      break
    }
    e <- unwrap_parens(inner[[2L]])
  }
  if (!is_wholenumber(extent)) {
    extent <- NULL
  }
  if (is.numeric(e) && length(e) >= 1L && !anyNA(e)) {
    # R truncates numeric subscripts toward zero; match the int() conversion
    # used by the generated Fortran before validating the resulting indices.
    indices <- trunc(e)
    if (any(indices <= 0)) {
      stop(
        "subscripts must be positive; R's negative (exclusion) and zero ",
        "subscripts are not supported: ",
        deparse1(e),
        call. = FALSE
      )
    }
    if (!is.null(extent) && any(indices > extent)) {
      stop(
        "subscript exceeds its dimension's extent (",
        as.integer(extent),
        "): ",
        deparse1(e),
        "; R's out-of-range subscripts (NA padding, vector growing) ",
        "are not supported",
        call. = FALSE
      )
    }
  }
  if (is_call(e, quote(`-`)) && length(e) == 2L) {
    stop(
      "negative subscripts (exclusion) are not supported: ",
      deparse1(e),
      call. = FALSE
    )
  }
  if (is_call(e, quote(`:`)) && length(e) == 3L && !is.null(extent)) {
    for (endpoint in as.list(e)[-1L]) {
      endpoint <- unwrap_parens(endpoint)
      if (is_wholenumber(endpoint) && endpoint > extent) {
        stop(
          "index range in x[a:b] exceeds its dimension's extent (",
          as.integer(extent),
          "): ",
          deparse1(e),
          "; R's out-of-range subscripts (NA padding, vector growing) ",
          "are not supported",
          call. = FALSE
        )
      }
    }
  }
  if (is_call(e, quote(c))) {
    for (arg in as.list(e)[-1L]) {
      check_subscript_expr(arg, extent = extent)
    }
  }
  invisible(NULL)
}

# Validate every non-missing subscript in `idx_args` against `base_var`'s
# statically known extents. Both reads and writes use this check.
check_subscript_exprs <- function(base_var, idx_args, scope) {
  extents <- subscript_axis_extents(base_var, length(idx_args))
  for (i in seq_along(idx_args)) {
    if (is_missing(idx_args[[i]])) {
      next
    }
    index <- unwrap_parens(idx_args[[i]])
    # A sequence includes its start even when the step skips the end.
    # A repeated index occurs only when the count is positive.
    if (is_call(index, "seq") || is_call(index, "rep.int")) {
      if (!is.null(resolve_local_closure(index[[1L]], scope))) {
        next
      }
      if (is_call(index, "seq")) {
        index <- unwrap_parens(match.call(seq.default, index)$from)
      } else {
        args <- match.call(rep.int, index)
        times <- unwrap_parens(args$times)
        if (!is_scalar_integerish(times) || times <= 0L) {
          next
        }
        index <- unwrap_parens(args$x)
      }
      if (!is.numeric(index)) {
        next
      }
    }
    check_subscript_expr(index, extent = extents[[i]])
  }
  invisible(NULL)
}

# Statically-known extent per subscript axis; NULL where symbolic/unknown.
# A single subscript on a rank>1 base is R's linear indexing -- its extent
# is the product of the dims when all of them are known.
# Used by: check_subscript_exprs()
subscript_axis_extents <- function(var, n_idx) {
  if (n_idx == 1L && var@rank == 0L) {
    return(list(1L))
  }
  dims <- var@dims
  if (n_idx == length(dims)) {
    return(lapply(dims, function(d) {
      if (is_wholenumber(d)) as.integer(d) else NULL
    }))
  }
  if (
    n_idx == 1L &&
      length(dims) > 1L &&
      all(vapply(dims, is_wholenumber, logical(1)))
  ) {
    return(list(prod(unlist(dims))))
  }
  rep(list(NULL), n_idx)
}
