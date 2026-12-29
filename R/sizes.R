check_type_call <- function(cl) {
  if (length(cl) > 2) {
    stop("only one variable can be declared per type() call")
  }
  args <- as.list(cl)[-1]
  if (length(names(args)) != 1) {
    stop("name must be provided as: type(<name> = <mode>(<<dims>>)")
  }
  mode_expr <- args[[1]]
  mode_sym <- if (is.call(mode_expr)) mode_expr[[1L]] else mode_expr
  if (
    !is.symbol(mode_sym) ||
      !as.character(mode_sym) %in% .atomic_type_names
  ) {
    stop("only atomic modes are supported, not: ", deparse1(mode_sym))
  }
  if (!is.call(mode_expr)) {
    stop(
      "the mode must be a call with dimensions, as in: type(",
      names(args),
      " = ",
      as.character(mode_sym),
      "(<dims>))"
    )
  }
}


type_call_to_var <- function(cl) {
  check_type_call(cl)
  r_name <- names(cl)[-1]
  mode <- as.character(cl[[2L]][[1L]])
  if (identical(mode, "character")) {
    # No Fortran translation exists; refuse at the declaration instead of
    # surfacing an internal error from the code generator.
    stop(
      "in declare(type(",
      r_name,
      " = character(...))): character values are not supported by quickr",
      call. = FALSE
    )
  }
  Variable(
    name = fortranize_name(r_name),
    r_name = r_name,
    mode = mode,
    dims = unname(as.list(cl[[2]])[-1])
  )
}

var_to_type_call <- function(var) {
  arg <- as.call(c(as.symbol(var@mode), var@dims))
  arg <- setNames(list(arg), var@r_name %||% var@name)
  as.call(c(quote(type), arg))
}


get_flattened_args <- function(cl) {
  # flatten exprs from `{` in usage like declare({ ... })`
  args <- as.list(cl)[-1]
  args <- lapply(args, function(e) {
    if (is_missing(e)) {
      NULL
    } else if (is_call(e, quote(`{`))) {
      get_flattened_args(e)
    } else {
      list(e)
    }
  })
  unlist(args, recursive = FALSE)
}

self_evaluate <- function(...) sys.call()

substitute_declared_sizes <- function(e) {
  stopifnot(is_call(e, quote(`{`)))

  declared_names <- local({
    names_out <- character()
    walk <- function(node) {
      if (is_call(node, quote(declare))) {
        args <- get_flattened_args(node)
        for (a in args) {
          if (is_type_call(a)) {
            nm <- names(as.list(a)[-1])
            names_out <<- c(names_out, nm)
          }
        }
      }
      if (is.call(node)) {
        lapply(as.list(node), walk)
      }
    }
    walk(e)
    unique(names_out[nzchar(names_out)])
  })

  aliases <- new.env(parent = emptyenv())
  eval_env <- new.env(parent = emptyenv())
  for (name in all.names(e, functions = TRUE, unique = TRUE)) {
    assign(name, self_evaluate, eval_env)
  }
  eval_env <- new.env(parent = eval_env)
  for (name in all.names(e, functions = FALSE, unique = TRUE)) {
    assign(name, as.symbol(name), eval_env)
  }

  eval_env$`{` <- function(...) {
    as.call(c(list(quote(`{`)), list(...)))
  }

  eval_env$declare <- function(...) {
    args <- get_flattened_args(sys.call())
    args <- lapply(args, function(e) {
      if (is_type_call(e)) {
        var <- type_call_to_var(e)
        var@dims <- imap(var@dims, function(size, axis) {
          size_name <- as.symbol(get_size_name(var, axis))
          if (
            is.symbol(size) &&
              !exists(size, aliases) &&
              !(as.character(size) %in% declared_names)
          ) {
            # user defined implicit size_name alias
            assign(as.character(size), size_name, aliases)
            size <- size_name
          } else if (is_scalar_na(size)) {
            size <- size_name
          } else if (is_wholenumber(size)) {
            size <- as.integer(size)
          }
          size
        })
        e <- var_to_type_call(var)
      }
      e
    })

    as.call(c(quote(declare), args))
  }

  e <- eval(e, eval_env)

  # Now the 'aliases' env is populated; go through and substitute
  # size aliases with the actual size name.
  eval_env$declare <- function(...) {
    as.call(lapply(sys.call(), function(e) {
      if (is_type_call(e)) {
        e <- substitute_(e, aliases)
      }
      e
    }))
  }

  eval(e, eval_env)
}


# Follow stored copies back to the declared dimension. A caller can keep
# an earlier inquiry when the corresponding storage is visible there.
declared_dim <- function(dim, lookup = NULL) {
  if (is_call(dim, "quickr_storage_dim")) {
    found <- if (!is.null(lookup)) lookup(dim)
    if (!is.null(found)) {
      return(found)
    }
    return(declared_dim(dim[[4L]], lookup))
  }
  if (is.call(dim)) {
    return(as.call(lapply(as.list(dim), declared_dim, lookup)))
  }
  dim
}

# Storage inquiries use a native name. It matters for evaluation order,
# but is independent of the lexical symbols in the declaration.
dimension_symbols <- function(dim, include_storage = FALSE) {
  if (is_call(dim, "quickr_storage_dim")) {
    if (include_storage) dim[[2L]] else character()
  } else if (is.call(dim)) {
    unlist(
      lapply(as.list(dim)[-1L], dimension_symbols, include_storage),
      use.names = FALSE
    )
  } else if (is.symbol(dim)) {
    as.character(dim)
  } else {
    character()
  }
}

# A later write matters only if it can reach this use on a subsequent
# iteration or call. Count nested writes conservatively, including <<-.
size_binding_is_stable <- function(name, var, scope) {
  if (var@modified) {
    return(FALSE)
  }
  if (var@is_arg && !scope_is_closure(scope)) {
    return(TRUE)
  }
  binding <- scope_variable_binding(as.character(name), scope)
  owner <- binding$scope
  if (scope_kind(owner) == "closure_formals") {
    return(TRUE)
  }
  name <- as.symbol(binding$name)

  writes <- function(e, repeated) {
    if (!is.call(e)) {
      return(NULL)
    }
    op <- if (is.symbol(e[[1L]])) as.character(e[[1L]]) else ""
    repeated <- repeated || op %in% c("for", "while", "repeat", "function")
    here <- NULL
    if (op %in% c("<-", "=", "<<-", "for")) {
      target <- e[[2L]]
      if (is_call(target, quote(`[`))) {
        target <- target[[2L]]
      }
      if (identical(target, name)) here <- repeated
    }
    c(
      here,
      unlist(lapply(as.list(e)[-1L], writes, repeated), use.names = FALSE)
    )
  }
  sites <- writes(body(scope_closure(owner)), scope_is_closure(scope))
  # A local has an initializer. An argument already has its entry value.
  !any(sites) || (!var@is_arg && length(sites) <= 1L)
}

# A local initialized from unchanged inputs can still have a caller-visible
# size. Replaying its expression after a write or under a shadow would read
# a different value. Use the saved scalar in that case.
size_available_on_entry <- function(name, var, scope) {
  # A writable copy has no initializer that can be replayed on entry.
  if (
    (!var@is_arg && is.null(var@r)) ||
      !size_binding_is_stable(name, var, scope)
  ) {
    return(FALSE)
  }
  if (var@is_arg || is.numeric(var@r)) {
    return(TRUE)
  }

  owner <- scope_variable_binding(as.character(name), scope)$scope
  for (symbol in all.vars(var@r)) {
    input <- scope[[symbol]]
    if (
      !inherits(input, Variable) ||
        !input@is_arg ||
        !identical(input, owner[[symbol]]) ||
        !size_binding_is_stable(as.symbol(symbol), input, scope)
    ) {
      return(FALSE)
    }
  }
  TRUE
}

# A constructor evaluates its size here. Other callers only need the
# shape of an operand that has already gone through ordinary lowering.
r2size <- function(r, scope, hoist = NULL, sequence = FALSE) {
  read_variable <- if (is.null(hoist)) {
    scope_read_variable
  } else {
    hoist$read_variable
  }
  resolve <- function(x) r2size(x, scope, hoist, sequence)
  sanitize_dim <- function(dim) {
    if (is.symbol(dim) || is.call(dim)) {
      return(resolve(dim))
    }
    dim
  }

  resolve_var_dim <- function(var_expr, axis, expr = var_expr) {
    var <- read_variable(as.character(var_expr), scope)
    if (!inherits(var, Variable)) {
      stop("could not resolve size: ", deparse1(expr))
    }
    if (axis > var@rank) {
      stop("insufficient rank of variable in ", deparse1(expr))
    }
    sanitize_dim(var@dims[[axis]])
  }

  typeof(r) |>
    switch(
      integer = r,
      double = {
        if (is_wholenumber(r)) {
          as.integer(r)
        } else {
          stop("size must be an integer, found: ", r)
        }
      },
      symbol = {
        if (is_size_name(r)) {
          return(r)
        }
        var <- read_variable(as.character(r), scope)
        if (!inherits(var, Variable)) {
          stop("could not resolve size: ", as.character(r))
        }
        # !identical(): @mode can be NULL (deferred-mode binding)
        if (!identical(var@mode, "integer") || !passes_as_scalar(var)) {
          warning("size is not an integer:", as.character(r))
        }
        # A closure can use an unchanged argument or literal on entry.
        # Read other counts from the current binding at the statement.
        if (scope_is_closure(scope) && passes_as_scalar(var)) {
          entry <- size_available_on_entry(r, var, scope)
          if (!entry || var@is_arg) {
            # A scalar has no axis. Keep its native name even when a
            # later assignment shadows the argument before declarations
            # are emitted. Only an entry value is visible to the caller.
            return(call(
              "quickr_storage_dim",
              var@name,
              NULL,
              if (entry) as.symbol(var@name) else NA_integer_,
              at_use = !entry
            ))
          }
        } else if (sequence && !size_binding_is_stable(r, var, scope)) {
          # A sequence supplies its own runtime length.
          return(NA_integer_)
        }
        if ((var@is_arg && !var@modified) || identical(var@r, r)) {
          return(scope_fortran_symbol(r, scope))
        }
        resolve(var@r)
      },
      language = {
        op <- as.character(r[[1]])

        if (identical(op, "quickr_storage_dim")) {
          return(r)
        }

        if (identical(op, "as.integer")) {
          if (inherits(scope[["as.integer"]], LocalClosure)) {
            stop(
              "local as.integer() functions are not supported in size expressions",
              call. = FALSE
            )
          }
          # Record built-in coercion semantics so reparsing stored dimensions
          # and diag()'s implicit coercion do not consult local bindings.
          op <- "quickr_as_integer"
        }

        if (op %in% c("+", "-", "/", "*", "^", "%/%", "%%")) {
          args <- as.list(r)[-1]
          args <- lapply(args, resolve)
          if (any(map_lgl(args, is_scalar_na))) {
            return(NA_integer_)
          }
          cl <- as.call(c(r[[1]], args))
          if (all(map_lgl(args, is.atomic))) {
            cl <- eval(cl, baseenv())
          }
          return(cl)
        }

        switch(
          op,
          quickr_as_integer = {
            if (length(r) != 2L) {
              stop("as.integer() in a size expression expects one argument")
            }
            # A numeric literal is coerced here rather than recursed into:
            # r2size() rejects a non-whole double, which is exactly the
            # case as.integer() exists to handle.
            if (is.numeric(r[[2L]]) && length(r[[2L]]) == 1L) {
              return(as.integer(r[[2L]]))
            }
            # An explicit coercion is exactly what the "not an integer"
            # warning asks for, so don't also warn about the operand.
            # Compound operands still follow the existing size-expression
            # rules: e.g. as.integer(x + 0.5) rejects the fractional literal.
            # General real-valued size-expression parsing is deferred.
            inner <- withCallingHandlers(
              resolve(r[[2L]]),
              warning = function(w) {
                if (
                  grepl(
                    "size is not an integer",
                    conditionMessage(w),
                    fixed = TRUE
                  )
                ) {
                  invokeRestart("muffleWarning")
                }
              }
            )
            if (is.atomic(inner) && length(inner) == 1L) {
              if (is.na(inner)) {
                return(NA_integer_)
              }
              # truncates toward zero, as as.integer() does in R
              return(as.integer(inner))
            }
            call("quickr_as_integer", inner)
          },
          length = {
            var <- read_variable(as.character(r[[2L]]), scope)
            if (!inherits(var, Variable)) {
              stop("could not resolve size: ", deparse1(r))
            }
            if (var@rank == 1) {
              return(sanitize_dim(var@dims[[1L]]))
            }
            len <- reduce(var@dims, \(d1, d2) call("*", d1, d2))
            resolve(len)
          },
          `[` = {
            # [ only works when paired with dim()
            if (!is_call(r[[2L]], quote(dim))) {
              return(NA_integer_)
            }
            axis <- r[[3]]
            if (!is_wholenumber(axis)) {
              return(NA_integer_)
            }
            resolve_var_dim(r[[2L]][[2L]], axis, r)
          },
          # dim = {
          #
          # },
          nrow = resolve_var_dim(r[[2L]], 1L, r),
          ncol = resolve_var_dim(r[[2L]], 2L, r),
          NA_integer_
        )
      },
      NA_integer_
    )
}

r2dims <- function(r, scope, hoist) {
  if (is.call(r)) {
    as.character(r[[1]]) |>
      switch(
        dim = {
          var <- hoist$read_variable(as.character(r[[2L]]), scope)
          if (!inherits(var, Variable)) {
            stop("could not resolve dims: ", deparse1(r))
          }
          return(var@dims)
        },
        c = {
          args <- lapply(r[-1], r2dims, scope, hoist)
          dims <- unlist(args, recursive = FALSE)
          return(as.list(dims))
        },
        r <- list(r)
      )
  }
  lapply(r, r2size, scope, hoist)
}

get_size_name <- function(var, axis = NULL, name = var@name, rank = var@rank) {
  stopifnot(is.null(axis) || is_wholenumber(axis) && axis > 0)
  if (is.null(axis) || rank == 1 && axis == 1) {
    sprintf("%s__len_", name)
  } else {
    if (axis > rank) {
      stop("axis must not be > rank")
    }
    sprintf("%s__dim_%i_", name, axis)
  }
}

# TRUE when any of `var`'s dims is its own self-size symbol
# (`a__dim_1_`, `a__len_`), i.e. the variable was declared with unknown
# (NA) sizes that substitute_declared_sizes() rewrote. External
# variables receive those sizes as dummies; for locals they are
# phantoms, so the manifest declares such locals deferred-shape and
# relies on implicit allocation.
# Used by: manifest.R, check_assignment_compatible()
has_self_size_dims <- function(var) {
  stopifnot(inherits(var, Variable))
  any(vapply(
    seq_along(var@dims),
    function(i) {
      d <- var@dims[[i]]
      is.symbol(d) &&
        identical(as.character(d), get_size_name(var, axis = i))
    },
    logical(1)
  ))
}

is_deferred_local <- function(var) {
  # The dimensions of a capture describe the storage being read. Whether
  # a whole assignment may resize it comes from the original declaration.
  if (!is.null(var@capture_storage)) {
    return(var@capture_storage@deferred)
  }
  # An extent that is only available at the statement also needs a
  # deferred declaration. A previous writer may never have run.
  !var@is_external &&
    (has_self_size_dims(var) ||
      any(vapply(var@dims, is_scalar_na, logical(1))) ||
      needs_local_extent(var@dims))
}

# TODO: allow syntax like:
#   declare(type(a, b, c = integer(1)))
# or:
#   declare(type(a = , b = , c = integer(1)))
