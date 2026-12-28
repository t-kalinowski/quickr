# Scope helpers.
#
# quickr scopes are environments with reference semantics. Historically, we
# stored a lot of mutable state in ad-hoc env attributes and accessed it via a
# custom `@.quickr_scope` method, which can be confused with S7 `@` property
# access. These helpers make scope state access explicit and grep-able.

scope_state <- function(scope) {
  stopifnot(inherits(scope, "quickr_scope"))
  st <- attr(scope, "state", exact = TRUE)
  stopifnot(is.environment(st))
  st
}

scope_get <- function(scope, name, default = NULL) {
  stopifnot(inherits(scope, "quickr_scope"), is_string(name))
  st <- scope_state(scope)
  if (!exists(name, envir = st, inherits = FALSE)) {
    return(default)
  }
  get(name, envir = st, inherits = FALSE)
}

scope_set <- function(scope, name, value) {
  stopifnot(inherits(scope, "quickr_scope"), is_string(name))
  st <- scope_state(scope)
  assign(name, value, envir = st)
  invisible(scope)
}

scope_kind <- function(scope) {
  scope_state(scope)$kind
}

scope_closure <- function(scope) {
  scope_state(scope)$closure
}

scope_root <- function(scope) {
  scope_state(scope)$root
}

scope_is_closure <- function(scope) {
  inherits(scope, "quickr_scope") && identical(scope_kind(scope), "closure")
}

scope_vars <- function(scope) {
  vars <- as.list(scope)
  keep(vars, inherits, what = Variable)
}

scope_uses_rng <- function(scope) {
  isTRUE(scope_get(scope, "uses_rng", FALSE))
}

scope_mark_uses_rng <- function(scope) {
  scope_set(scope_root(scope), "uses_rng", TRUE)
  invisible(TRUE)
}

scope_variable_binding <- function(name, scope) {
  crossed_formals <- FALSE
  while (!exists(name, scope, inherits = FALSE)) {
    crossed_formals <- crossed_formals ||
      identical(scope_kind(scope), "closure_formals")
    scope <- parent.env(scope)
  }
  # Generated closures are root siblings. An ancestor's formals and locals
  # have no native host association, even when their actual argument is a root
  # binding. Check the physical owner before following argument aliases.
  if (crossed_formals && !identical(scope_kind(scope), "subroutine")) {
    stop(
      "local closure arguments cannot capture `",
      name,
      "` from an enclosing local closure; pass it as an explicit argument",
      call. = FALSE
    )
  }
  var <- get(name, scope, inherits = FALSE)
  var@argument_binding %||% list(scope = scope, name = name)
}

# Resolve emitted names through the current procedure and its native host.
# Lexical ancestors' locals are not visible to root-sibling procedures.
scope_fortran_binding <- function(name, scope) {
  stopifnot(is_string(name))
  while (inherits(scope, "quickr_scope")) {
    vars <- scope_vars(scope)
    names_f <- map_chr(vars, \(var) var@name %||% "")
    idx <- match(tolower(name), tolower(names_f))
    if (!is.na(idx)) {
      return(scope_variable_binding(names(vars)[[idx]], scope))
    }
    scope <- scope_state(scope)$fortran_parent
  }
  NULL
}

# Record binding identities, since separate procedures can reuse Fortran names.
# Callers also merge their compiled callees' write summaries into their scopes.
scope_mark_host_write <- function(scope, binding) {
  while (inherits(scope, "quickr_scope")) {
    writes <- scope_get(scope, "host_writes", list())
    if (!any(vapply(writes, identical, logical(1L), binding))) {
      scope_set(scope, "host_writes", c(writes, list(binding)))
    }
    scope <- parent.env(scope)
  }
  invisible()
}

scope_uses_errors_flag <- function(scope) {
  isTRUE(scope_get(scope, "uses_errors", FALSE))
}

scope_mark_uses_errors_flag <- function(scope) {
  scope_set(scope, "uses_errors", TRUE)
  invisible(TRUE)
}

scope_uses_openmp_flag <- function(scope) {
  isTRUE(scope_get(scope, "uses_openmp", FALSE))
}

scope_mark_uses_openmp_flag <- function(scope) {
  scope_set(scope, "uses_openmp", TRUE)
  invisible(TRUE)
}

# Generated closures are sibling procedures in the root subroutine. Their
# lexical ancestors' locals and formals are not native host-associated storage.
scope_procedure_vars <- function(scope) {
  stopifnot(inherits(scope, "quickr_scope"))
  vars <- list()
  while (inherits(scope, "quickr_scope")) {
    vars <- c(vars, scope_vars(scope))
    scope <- scope_state(scope)$fortran_parent
  }
  vars
}

# Resolve dimensions against this variable's storage, retaining the previous
# expression for declarations outside its scope and the C bridge. Each stored
# copy gets its own size inquiry, even if its source later changes shape.
storage_dimension_view <- function(var) {
  stopifnot(inherits(var, Variable), !is.null(var@name))
  var@dims <- lapply(seq_along(var@dims), function(axis) {
    dim <- var@dims[[axis]]
    if (
      is_wholenumber(dim) ||
        (is_call(dim, "quickr_storage_dim") &&
          identical(dim[[2L]], var@name) &&
          identical(dim[[3L]], axis))
    ) {
      dim
    } else {
      call("quickr_storage_dim", var@name, as.integer(axis), dim)
    }
  })
  var
}

has_storage_dims <- function(var) {
  any(vapply(
    var@dims,
    function(dim) "quickr_storage_dim" %in% all.names(dim),
    logical(1L)
  ))
}

# A closure's captured arrays and array formals keep dimensions from their
# original scope. Reading their scalar names in the closure could find shadows.
scope_read_variable <- function(name, scope, var = get0(name, scope)) {
  if (!inherits(var, Variable) || passes_as_scalar(var)) {
    return(var)
  }
  root <- scope_root(scope)
  if (!identical(scope, root)) {
    # Captured and formal storage keep their existing runtime shape checks.
    var@input_shape <- NULL
  }
  owner <- scope
  while (inherits(owner, "quickr_scope")) {
    if (exists(name, owner, inherits = FALSE)) {
      if (identical(scope, root) && identical(owner, root) && var@is_arg) {
        var@input_shape <- lapply(seq_len(var@rank), function(axis) {
          list(variable = name, axis = axis)
        })
      }
      if (
        identical(scope_kind(owner), "closure_formals") || has_storage_dims(var)
      ) {
        return(storage_dimension_view(var))
      }
      return(var)
    }
    if (identical(scope_kind(owner), "closure_formals")) {
      return(storage_dimension_view(var))
    }
    owner <- parent.env(owner)
  }
  var
}

scope_add_internal_proc <- function(scope, proc) {
  stopifnot(is.list(proc), is_string(proc$name), is_string(proc$code))
  root <- scope_state(scope_root(scope))
  root$internal_procs[[proc$name]] <- proc
  invisible(proc)
}
