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

scope_var_by_fortran_name <- function(scope, name) {
  stopifnot(inherits(scope, "quickr_scope"), is_string(name))
  vars <- scope_vars(scope)
  var_names <- map_chr(vars, \(var) var@name %||% "")
  idx <- match(tolower(name), tolower(var_names))
  if (is.na(idx)) {
    return(NULL)
  }
  vars[[idx]]
}

assignment_fortran_name <- function(name, scope) {
  stopifnot(is_string(name))
  base <- fortranize_name(name)
  used <- unique(c(
    scope_fortran_names(scope),
    scope_state(scope)$registry$generated
  ))
  if (
    (scope_is_closure(scope) && inherits(get0(name, scope), Variable)) ||
      tolower(base) %in% tolower(used)
  ) {
    make_shadow_fortran_name(scope, base, used = used)
  } else {
    base
  }
}

scope_unique_var <- function(scope, ...) {
  state <- scope_state(scope)
  prefix <- switch(
    state$kind,
    block = "btmp",
    closure = "ctmp",
    subroutine = "tmp"
  )
  used <- tolower(c(scope_fortran_names(scope), state$registry$reserved))
  counter <- state$counter
  repeat {
    counter$i <- counter$i + 1L
    name <- paste0(prefix, counter$i, "_")
    if (!tolower(name) %in% used) {
      break
    }
  }

  var <- Variable(..., name = name, is_temporary = TRUE)
  scope[[name]] <- var
  state$registry$generated <- union(state$registry$generated, name)
  var
}

scope_reserve_fortran_name <- function(scope, name) {
  stopifnot(is_string(name))
  registry <- scope_state(scope)$registry
  registry$generated <- union(registry$generated, name)
  registry$reserved <- union(registry$reserved, name)
  invisible(name)
}

scope_unique_proc <- function(scope) {
  root <- scope_state(scope_root(scope))
  # A source name such as closure1. can map to a generated Fortran name.
  repeat {
    root$proc_index <- root$proc_index + 1L
    name <- paste0("closure", root$proc_index, "_")
    if (!name %in% root$source_names) {
      return(name)
    }
  }
}
