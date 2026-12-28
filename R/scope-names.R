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
    scope_generated_fortran_names(scope)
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
  f <- scope_get(scope, "get_unique_var")
  stopifnot(is.function(f))
  f(...)
}

scope_generated_fortran_names <- function(scope) {
  registry <- scope_get(scope, "generated_name_state")
  stopifnot(is.environment(registry))
  registry$fortran_names
}

scope_reserve_fortran_name <- function(scope, name) {
  stopifnot(is_string(name))
  registry <- scope_get(scope, "generated_name_state")
  registry$fortran_names <- union(registry$fortran_names, name)
  registry$reserved_names <- union(registry$reserved_names, name)
  invisible(name)
}

scope_unique_proc <- function(scope, prefix = "closure") {
  stopifnot(is_string(prefix))
  f <- scope_get(scope, "get_unique_proc")
  stopifnot(is.function(f))
  f(prefix = prefix)
}
