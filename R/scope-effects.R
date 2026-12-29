# Captures are identified by the R binding, even when a caller shadows its
# name. Only root storage can be host-associated in a generated procedure.
scope_record_host_reads <- function(scope, reads) {
  if (length(reads) && scope_is_closure(scope)) {
    state <- scope_state(scope)
    state$host_reads <- c(state$host_reads, reads)
  }
  invisible()
}

has_binding <- function(bindings, binding) {
  any(vapply(bindings, identical, logical(1L), binding))
}

# A conditional local can still refer to the host, even through a chain of
# bare arguments. Keep the local identity for output aliasing and resolve
# the possible host only when comparing reads to host writes.
possible_host_binding <- function(binding) {
  if (
    scope_is_closure(binding$scope) &&
      !is.null(binding$scope[[binding$name]]@capture_storage)
  ) {
    binding$scope <- scope_root(binding$scope)
  }
  binding
}

bindings_overlap <- function(reads, writes) {
  any(vapply(
    reads,
    function(binding) has_binding(writes, binding),
    logical(1L)
  ))
}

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

# Nested consumers need the same write history. Observe the suffix produced
# by this translation without consuming it or dropping a repeated write.
scope_capture_writes <- function(scope, expr) {
  state <- scope_state(scope)
  before <- length(state$host_writes)
  value <- force(expr)
  list(
    value = value,
    writes = utils::tail(state$host_writes, length(state$host_writes) - before)
  )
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
  scope_record_host_reads(scope, proc$host_reads)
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
