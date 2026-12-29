# Each statement owns one hoist. Even an unbraced loop body must run
# its hoisted code on every iteration. A procedure prefix requires void
# statements. Braced expressions retain the last value for their caller.
compile_statements <- function(stmts, scope, ..., require_void = TRUE) {
  code <- vector("list", length(stmts))
  value <- NULL
  parallel <- NULL
  for (i in seq_along(stmts)) {
    stmt <- stmts[[i]]
    # Only this sequence can carry a directive across declarations. A
    # nested branch or loop body starts its own sequence with none pending.
    h <- new_hoist(scope)
    h$parallel <- parallel
    result <- tryCatch(
      {
        if (
          !is.null(parallel) &&
            !is_call(stmt, "declare") &&
            !is_parallel_target_stmt(stmt)
        ) {
          stop_parallel_target()
        }
        out <- r2f(stmt, scope, ..., hoist = h, position = "statement")
        if (require_void && !is.null(out@value)) {
          stop(
            "all expressions except the final return must compile to a statement (no value); found: ",
            deparse1(stmt),
            call. = FALSE
          )
        }
        out
      },
      error = identity
    )

    if (inherits(result, "error")) {
      if (!h$defer_errors) {
        stop(result)
      }
      # Preserve work emitted before the failure. A failed procedure prefix
      # leaves no reachable return expression to lower.
      emit_quickr_error_if(".true.", conditionMessage(result), h, scope)
      code[[i]] <- h$render("")
      if (require_void) {
        return(list(
          code = str_flatten_lines(code),
          value = NULL,
          error = result
        ))
      }
      value <- NULL
    } else {
      code[[i]] <- h$render(result)
      value <- result@value
    }
    parallel <- h$parallel
  }
  if (!is.null(parallel)) {
    stop_parallel_target()
  }
  list(code = str_flatten_lines(code), value = value, error = NULL)
}

compile_statement <- function(stmt, scope, ...) {
  result <- compile_statements(list(stmt), scope, ..., require_void = FALSE)
  Fortran(result$code, result$value)
}
