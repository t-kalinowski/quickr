# r2f-random.R
# Handlers for random number generation: runif

# --- Handlers ---

r2f_handlers[["runif"]] <- function(args, scope, ..., hoist = NULL) {
  scope_mark_uses_rng(scope)

  dims <- r2dims(args$n, scope, hoist)
  var <- Variable("double", dims)
  count <- if (!passes_as_scalar(var)) dims2f(dims, scope)

  min <- args$min %||% 0
  max <- args$max %||% 1
  default_min <- identical(min, 0) || identical(min, 0L)
  default_max <- identical(max, 1) || identical(max, 1L)

  if (default_min && default_max) {
    get1rand <- "unif_rand()"
  } else {
    bounds <- capture_operands(
      list(min, max),
      scope,
      hoist,
      function(arg, h) list(value = r2f(arg, scope, ..., hoist = h))
    )
    # The count is a size expression, evaluated before either bound.
    # Preserve a dynamic count if a bound can change its inputs.
    if (
      !is_wholenumber(dims[[1L]]) &&
        any(map_lgl(bounds, \(b) length(b$writes) > 0L))
    ) {
      count <- materialize_via_hoist(count, "integer", NULL, hoist)
    }

    # R evaluates both bounds once. The implied-do repeats the whole
    # expression for each draw, and the lower bound occurs twice.
    .[min, max] <- lapply(replay_operands(bounds, hoist), function(bound) {
      hoist_unless_name(bound$value, hoist)
    })
    get1rand <- if (default_min) {
      glue("unif_rand() * {max}")
    } else {
      glue("({min} + (unif_rand() * ({max} - {min})))")
    }
  }

  if (passes_as_scalar(var)) {
    fortran <- get1rand
  } else {
    tmp_i <- scope_unique_var(scope, "integer") ## would be better as uint64...
    fortran <- glue("[({get1rand}, {tmp_i}=1, {count})]")
  }

  # The wrapper manages RNG state, but the draw itself is still inline.
  hoist$pending_rng <- TRUE
  Fortran(fortran, var)
}
