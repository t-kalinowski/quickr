# Handler registry and registration helpers.

r2f_handlers <- new.env(parent = emptyenv())

## ??? export as S7::convert() methods?
register_r2f_handler <- function(
  name,
  fun,
  dest_supported = NULL,
  match_fun = TRUE
) {
  stopifnot(is.function(fun))

  handler <- if (inherits(fun, R2FHandler)) fun else R2FHandler(fun)

  # Resolve named handlers at dispatch so coverage instrumentation can rebind them.
  handler@fun_name <- registered_fun_name(substitute(fun), fun)

  if (!is.null(dest_supported)) {
    handler@dest_supported <- isTRUE(dest_supported)
  }

  if (isTRUE(match_fun)) {
    handler@match_fun <- NULL
  } else if (
    is.null(match_fun) || isFALSE(match_fun) || is.function(match_fun)
  ) {
    handler@match_fun <- match_fun
  } else {
    stop("match_fun must be TRUE, FALSE, NULL, or a function")
  }

  for (nm in name) {
    r2f_handlers[[nm]] <- handler
  }
  invisible(handler)
}


# The name to re-resolve a registered handler by, or NULL if there isn't one.
#
# `expr` is the unevaluated `fun` argument and `fun` its value. A name is only
# usable if `expr` is a symbol *and* it names this same function in a namespace
# -- the only environment covr rebinds into. Local closures cannot be resolved
# this way, nor can expressions such as `r2f_handlers[["<-"]]`.
registered_fun_name <- function(expr, fun) {
  if (!is.symbol(expr)) {
    return(NULL)
  }
  name <- as.character(expr)
  env <- environment(fun)
  if (!is.environment(env) || !isNamespace(env)) {
    return(NULL)
  }
  if (!identical(get0(name, envir = env, mode = "function"), fun)) {
    return(NULL)
  }
  name
}


# --- Handler Lookup ---

get_r2f_handler <- function(name) {
  stopifnot("All functions called must be named as symbols" = is.symbol(name))
  handler <- get0(name, r2f_handlers) %||%
    stop("Unsupported function: ", name, call. = FALSE)
  resolve_handler_fun(handler)
}


# Swap in the handler's current namespace binding, so an instrumented or
# otherwise rebound copy is dispatched instead of the one captured at
# registration. Only handlers registered as namespace-level named functions
# carry a `fun_name`; for every other handler this is a property read and a
# return. See register_r2f_handler() for why the name is recorded.
resolve_handler_fun <- function(handler) {
  if (!inherits(handler, R2FHandler)) {
    return(handler)
  }
  name <- handler@fun_name
  if (!is_string(name)) {
    return(handler)
  }
  current <- get0(name, envir = environment(handler), mode = "function")
  if (is.null(current) || identical(current, S7_data(handler))) {
    return(handler)
  }
  S7_data(handler) <- current
  handler
}


# Registered handlers can opt out of matching or supply a signature.
# Otherwise match the visible R function, using the default method for
# generics such as seq(). Leave primitives and special forms as written.
match_handler_call <- function(call, callable, handler) {
  fun <- if (inherits(handler, R2FHandler)) handler@match_fun
  if (is.null(fun)) {
    search <- parent.env(globalenv())
    fun <- get0(callable, search, mode = "function")
    if ("UseMethod" %in% all.names(body(fun))) {
      fun <- get0(
        paste0(callable, ".default"),
        search,
        mode = "function",
        ifnotfound = fun
      )
    }
  }
  if (typeof(fun) == "closure") match.call(fun, call) else call
}

invoke_handler <- function(handler, ..., use) {
  # A request belongs to this operand. Only handlers that declare it
  # receive it, so forwarding ... cannot pass it on to a child.
  if (use != "value" && "use" %in% names(formals(handler))) {
    return(run_handler(handler, ..., use = use))
  }
  run_handler(handler, ...)
}

run_handler <- function(handler, ...) {
  if (!isTRUE(getOption("quickr.r2f.debug"))) {
    return(handler(...))
  }
  result <- try(handler(...))
  if (inherits(result, "try-error")) {
    debugonce(handler)
    handler(...)
  }
  result
}

dest_supported_for_call <- function(call) {
  call <- unwrap_parens(call)
  if (!is.call(call) || !is.symbol(call[[1L]])) {
    return(FALSE)
  }
  handler <- r2f_handlers[[as.character(call[[1L]])]]
  inherits(handler, R2FHandler) && handler@dest_supported
}

# --- Default Handlers ---

.r2f_handler_not_implemented_yet <- function(e, scope, ...) {
  stop(
    gettextf("'%s' is not implemented yet", as.character(e[[1L]])),
    call. = FALSE
  )
}
