# Recursive R-to-Fortran translation. Handlers return a Fortran expression
# or statement and record work that must precede it in the statement hoist.

# --- Scope Helpers ---

logical_as_int_symbol <- function(var) {
  inherits(var, Variable) &&
    identical(var@mode, "logical") &&
    logical_as_int(var)
}

scope_is_closure <- function(scope) {
  inherits(scope, "quickr_scope") && identical(scope_kind(scope), "closure")
}

scope_fortran_names <- function(scope) {
  stopifnot(inherits(scope, "quickr_scope"))
  out <- character()
  while (inherits(scope, "quickr_scope")) {
    vars <- scope_vars(scope)
    out <- c(out, map_chr(vars, \(v) v@name %||% ""))
    scope <- parent.env(scope)
  }
  unique(out[nzchar(out)])
}

make_shadow_fortran_name <- function(
  scope,
  base,
  suffix = "__local_",
  used = scope_fortran_names(scope)
) {
  stopifnot(inherits(scope, "quickr_scope"), is_string(base), is_string(suffix))
  used <- tolower(used)
  candidate <- paste0(base, suffix)
  if (!tolower(candidate) %in% used) {
    return(candidate)
  }
  i <- 1L
  repeat {
    candidate <- paste0(base, suffix, i, "_")
    if (!tolower(candidate) %in% used) {
      return(candidate)
    }
    i <- i + 1L
  }
}


# --- Main Translation Engine ---

r2f <- function(
  e,
  scope = NULL,
  ...,
  calls = character(),
  hoist = NULL,
  needs_value = NULL
) {
  ## 'hoist' is a per-statement context that handlers can use to pre-emit some
  ## Fortran code. E.g., to setup a temporary variable if the generated Fortran
  ## code doesn't neatly translate into a single expression.
  render_hoist <- is.null(hoist)
  needs_value <- needs_value %||% !render_hoist
  if (render_hoist) {
    hoist <- new_hoist(scope)
  }

  fortran <- tryCatch(
    switch(
      typeof(e),
      language = {
        if (isTRUE(hoist$defer_builtin_arity_error)) {
          arity_error <- lazy_builtin_arity_error(e, scope, recursive = FALSE)
          if (!is.null(arity_error)) {
            stop_deferred_branch_error(arity_error)
          }
        }

        # A local closure takes precedence over a registered handler.
        # Keep its original call as the source. Builtins retain the matched
        # call so later dimension inference sees the normalized arguments.
        callable <- unwrap_parens(e[[1L]])
        closure <- resolve_local_closure(callable, scope)
        if (!is.null(closure)) {
          lower_local_closure_call(
            e,
            callable,
            closure,
            scope,
            ...,
            hoist = hoist,
            needs_value = needs_value
          )
        } else {
          handler <- get_r2f_handler(callable)
          e <- match_handler_call(e, callable, handler)
          invoke_handler(
            handler,
            as.list(e)[-1L],
            scope,
            ...,
            calls = c(calls, as.character(callable)),
            hoist = hoist
          )
        }
      },
      symbol = lower_symbol(e, scope, hoist),
      integer = ,
      double = ,
      complex = ,
      logical = atomic2Fortran(e),
      `NULL` = Fortran("", NULL),
      closure = {
        if (is.null(name <- attr(e, "name", TRUE))) {
          name <- if (is.symbol(name <- substitute(e))) {
            as.character(name)
          } else {
            "anonymous_function"
          }
        }

        stopifnot(is.null(scope))
        new_fortran_subroutine(name, e)
      },

      stop_static_mode_error(
        paste0("Unsupported object type encountered: ", typeof(e)),
        hoist
      )
    ),
    error = function(error) {
      if (
        !render_hoist || needs_value || !isTRUE(hoist$defer_builtin_arity_error)
      ) {
        stop(error)
      }
      emit_quickr_error_if(".true.", conditionMessage(error), hoist, scope)
      Fortran("")
    }
  )

  fortran@r <- e
  if (render_hoist) {
    combined <- hoist$render(fortran)
    attributes(combined) <- attributes(fortran)
    combined
  } else {
    fortran
  }
}


lower_symbol <- function(e, scope, hoist) {
  name <- as.character(e)
  var <- scope_read_variable(name, scope)
  if (inherits(var, SvdResult)) {
    stop("svd() results must be accessed with $d, $u, or $v", call. = FALSE)
  }
  # A same-named R object in the enclosing environment cannot supply the
  # declaration for a formal argument.
  if (!inherits(var, Variable)) {
    if (name %in% names(formals(scope_closure(scope)))) {
      stop(
        "arg not declared: ",
        name,
        ". Add declare(type(",
        name,
        " = ...))",
        call. = FALSE
      )
    }
    if (isTRUE(hoist$defer_static_mode_error)) {
      stop_deferred_branch_error(paste0("object '", name, "' not found"))
    }
    return(Fortran(name))
  }

  code <- var@name %||% name
  # Logical inputs use integer storage at the C boundary.
  if (logical_as_int_symbol(var)) {
    return(Fortran(paste0("(", code, "/=0)"), var, logical_booleanized = TRUE))
  }
  Fortran(code, var)
}


# --- Atomic Conversion ---

atomic2Fortran <- function(x) {
  if (is_scalar_na(x)) {
    stop("NA literals are not supported", call. = FALSE)
  }
  stopifnot(is_scalar_atomic(x))
  if (is.infinite(x)) {
    stop("Infinite literals are not supported", call. = FALSE)
  }
  s <- switch(
    typeof(x),
    double = ,
    integer = num2fortran(x),
    logical = if (x) ".true." else ".false.",
    complex = sprintf("(%s, %s)", num2fortran(Re(x)), num2fortran(Im(x)))
  )
  Fortran(s, Variable(typeof(x)))
}

num2fortran <- function(x) {
  stopifnot(typeof(x) %in% c("integer", "double"))
  digits <- 7L
  nsmall <- switch(typeof(x), integer = 0L, double = 1L)
  repeat {
    s <- format.default(x, digits = digits, nsmall = nsmall, scientific = 1L)
    if (x == eval(str2lang(s))) {
      # eval() needed for negative and complex numbers
      break
    }
    add(digits) <- 1L
    if (digits > 22L) {
      stop("number formatting error: ", x, " formatted as : ", s)
    }
  }
  paste0(s, switch(typeof(x), double = "_c_double", integer = "_c_int"))
}
