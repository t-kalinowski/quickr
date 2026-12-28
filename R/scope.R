new_ordered_env <- function(parent = emptyenv()) {
  env <- new.env(parent = parent)
  class(env) <- "quickr_ordered_env"
  env
}

#' @export
`[[<-.quickr_ordered_env` <- function(x, name, value) {
  attr(x, "ordered_names") <- unique(c(attr(x, "ordered_names", TRUE), name))
  # Allow scopes to pre-declare which symbols are "return" variables (external
  # outputs). When logical, quickr represents these using integer storage.
  if (inherits(value, Variable)) {
    return_names <- if (inherits(x, "quickr_scope")) {
      scope_state(x)$return_names
    } else {
      attr(x, "return_names", exact = TRUE)
    }
    if (!is.null(return_names) && as.character(name) %in% return_names) {
      value@is_return <- TRUE
      if (identical(value@mode, "logical")) {
        value@logical_as_int <- TRUE
      }
    }
  }
  assign(name, value, envir = x)
  x
  # NextMethod()
}

#' @export
`[[.quickr_ordered_env` <- function(x, name) {
  get0(name, x) # name can be a symbols too
}

#' @export
names.quickr_ordered_env <- function(x) {
  all_names <- ls(envir = x, sorted = FALSE)
  ordered_names <- attr(x, "ordered_names", TRUE)
  if (!setequal(all_names, ordered_names)) {
    stop("untracked name")
  }
  ordered_names
}

#' @export
as.list.quickr_ordered_env <- function(x, ...) {
  out <- as.list.environment(x, all.names = TRUE, ...)
  out[names.quickr_ordered_env(x)]
}

#' @export
print.quickr_ordered_env <- function(x, ...) {
  emit("env (class: ", str_flatten_commas(class(x)), ") with bindings:")
  str(as.list.quickr_ordered_env(x), no.list = TRUE)
}


# The environment chain models R lexical lookup. Fortran internal procedures
# are siblings, so a formal scope's native parent is always the root.
new_scope <- function(
  closure,
  parent = emptyenv(),
  kind = "subroutine",
  return_names = character(),
  source_names = character(),
  defer_errors = FALSE,
  forbid_superassign = character()
) {
  scope <- new_ordered_env(parent = parent)
  class(scope) <- c("quickr_scope", class(scope))
  state <- new.env(parent = emptyenv())
  attr(scope, "state") <- state

  state$closure <- closure
  state$kind <- kind
  state$return_names <- return_names
  state$forbid_superassign <- forbid_superassign
  state$host_writes <- list()
  state$uses_errors <- FALSE
  state$openmp <- NULL
  if (kind == "subroutine") {
    state$root <- scope
    state$ordinary_writes <- character()
    state$point_allocations <- character()
    state$internal_procs <- list()
    state$proc_index <- 0L
    state$source_names <- tolower(source_names)
    state$uses_rng <- FALSE
    state$uses_openmp <- FALSE
  } else {
    state$root <- scope_root(parent)
  }
  state$fortran_parent <- if (kind == "closure_formals") state$root else parent

  # Nested blocks share a statement's counter. Each new statement can
  # reuse those names, but later procedure locals must avoid all of them.
  if (kind == "block") {
    outer <- scope_state(parent)
    state$defer_errors <- outer$defer_errors
    state$registry <- outer$registry
  } else {
    state$defer_errors <- defer_errors
    state$registry <- new.env(parent = emptyenv())
    state$registry$generated <- character()
    state$registry$reserved <- character()
  }
  if (kind == "block" && outer$kind == "block") {
    state$counter <- outer$counter
  } else {
    state$counter <- new.env(parent = emptyenv())
    state$counter$i <- 0L
  }
  scope
}

scope_return_var_names <- function(scope) {
  stopifnot(inherits(scope, "quickr_scope"))
  return_var_names <- closure_return_var_names(scope_closure(scope))
  if (!length(return_var_names)) {
    return(return_var_names)
  }

  is_list_return <- is_call(last(body(scope_closure(scope))), quote(list))
  values <- unname(return_var_names)
  names_in <- names(return_var_names)
  if (is.null(names_in)) {
    names_in <- rep("", length(values))
  }

  expanded_values <- character()
  expanded_names <- character()

  for (i in seq_along(values)) {
    value <- values[[i]]
    name <- names_in[[i]]
    obj <- get0(value, scope, inherits = FALSE)
    if (inherits(obj, SvdResult)) {
      comps <- list(d = obj@d, u = obj@u, v = obj@v)
      comps <- drop_nulls(comps)
      comp_names <- names(comps)
      name_prefix <- if (!is_list_return && identical(name, value)) "" else name
      if (nzchar(name_prefix)) {
        comp_names <- paste0(name_prefix, ".", comp_names)
      }
      expanded_values <- c(
        expanded_values,
        map_chr(comps, \(var) var@name)
      )
      expanded_names <- c(expanded_names, comp_names)
      next
    }

    expanded_values <- c(expanded_values, value)
    expanded_names <- c(expanded_names, name)
  }

  names(expanded_values) <- expanded_names
  expanded_values
}


#' @export
`@.quickr_scope` <- function(x, name) {
  scope_state(x)[[as.character(name)]]
}

#' @export
`@<-.quickr_scope` <- function(x, name, value) {
  state <- scope_state(x)
  state[[as.character(name)]] <- value
  x
}

#' @importFrom utils .AtNames findMatches
#' @export
.AtNames.quickr_scope <- function(x, pattern = "") {
  nms <- names(attributes(x)) %||% character()
  st <- attr(x, "state", exact = TRUE)
  if (is.environment(st)) {
    nms <- unique(c(nms, ls(envir = st, all.names = TRUE)))
  }
  findMatches(pattern, nms)
}
