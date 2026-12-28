# A procedure summarizes its own writes, including called procedures.
# Keep repeated writes until the procedure is complete so a loop can see a
# second write to the same binding. Binding identity includes the R scope.
scope_record_host_writes <- function(scope, writes) {
  if (length(writes)) {
    state <- scope_state(scope)
    state$host_writes <- c(state$host_writes, writes)
  }
  invisible()
}

# The same R closure can require different native argument or result types.
# Share a procedure only when its complete definition matches. Keep the
# generated name separate so a new call cannot change an earlier call's ABI.
scope_intern_proc <- function(scope, name, definition) {
  root <- scope_state(scope_root(scope))
  variants <- root$internal_procs[[name]]
  for (symbol in names(variants)) {
    if (identical(variants[[symbol]], definition)) {
      return(symbol)
    }
  }
  symbol <- if (length(variants)) scope_unique_proc(scope) else name
  root$internal_procs[[name]][[symbol]] <- definition
  symbol
}

# Lexical lookup follows the definition environment. Each call contributes
# its own effects to the caller, including calls to shared procedures.
scope_register_call <- function(scope, proc) {
  state <- scope_state(scope)
  proc$name <- scope_intern_proc(scope, proc$name, proc$definition)
  scope_record_host_writes(scope, proc$host_writes)
  state$uses_errors <- state$uses_errors || proc$uses_errors
  proc
}

scope_uses_errors <- function(scope) {
  scope_state(scope)$uses_errors
}

# The procedure propagates its errors. The root supplies the shared buffer.
scope_mark_uses_errors <- function(scope) {
  state <- scope_state(scope)
  state$uses_errors <- TRUE
  root <- scope_state(state$root)
  root$uses_errors <- TRUE
  invisible()
}

scope_uses_rng <- function(scope) {
  scope_state(scope)$uses_rng
}

scope_mark_uses_rng <- function(scope) {
  root <- scope_state(scope_root(scope))
  root$uses_rng <- TRUE
  invisible()
}

scope_uses_openmp <- function(scope) {
  scope_state(scope)$uses_openmp
}

scope_mark_uses_openmp <- function(scope) {
  root <- scope_state(scope_root(scope))
  root$uses_openmp <- TRUE
  invisible()
}
