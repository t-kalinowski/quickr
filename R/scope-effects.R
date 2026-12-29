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

# Lexical lookup follows the definition environment. Effects flow to
# the caller, and all procedures are emitted in the root subroutine.
scope_register_call <- function(scope, proc) {
  state <- scope_state(scope)
  root <- scope_state(state$root)
  root$internal_procs[[proc$name]] <- proc
  scope_record_host_writes(scope, proc$host_writes)
  state$uses_errors <- state$uses_errors || proc$uses_errors
  invisible(proc)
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
