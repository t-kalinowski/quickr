# A straight-line assignment can read the dummy and introduce a local
# afterwards. Find formals whose reads can reach both bindings. Those
# need one initialized local, shared by every path through the procedure.
control_flow_formals <- function(stmts, formals) {
  if (!length(formals)) {
    return(character())
  }

  # 'bound' contains definite assignments along the current path.
  # 'written' also includes assignments visited on other paths.
  written <- reads <- copies <- character()
  visit <- function(expr, bound) {
    if (is.symbol(expr)) {
      name <- as.character(expr)
      if (name %in% formals && !name %in% bound) {
        reads <<- c(reads, name)
        if (name %in% written) copies <<- union(copies, name)
      }
    }
    if (!is.call(expr) || is_function_call(expr)) {
      return(bound)
    }

    op <- if (is.symbol(expr[[1L]])) as.character(expr[[1L]]) else ""
    if (op == "if") {
      visit(expr[[2L]], bound)
      yes <- visit(expr[[3L]], bound)
      no <- if (length(expr) == 4L) visit(expr[[4L]], bound) else bound
      return(intersect(yes, no))
    }

    if (op %in% c("<-", "=", "for")) {
      current <- visit(expr[[3L]], bound)
      lhs <- expr[[2L]]
      if (is_call(lhs, "[")) {
        visit(lhs, current)
        lhs <- lhs[[2L]]
      }
      if (is.symbol(lhs) && as.character(lhs) %in% formals) {
        written <<- union(written, as.character(lhs))
        current <- union(current, as.character(lhs))
      }
      if (op != "for") {
        return(current)
      }
      # The iterable runs once, before the first iteration.
      before <- length(reads)
      visit(expr[[4L]], current)
    } else {
      before <- length(reads)
      current <- bound
      for (i in seq_along(expr)[-1L]) {
        current <- visit(expr[[i]], current)
      }
    }

    if (op %in% c("for", "while", "repeat")) {
      # A read before a definite assignment can see a previous iteration's
      # write. The loop itself need not execute, so it defines no new locals
      # on every path to the following statement.
      incoming <- utils::tail(reads, length(reads) - before)
      copies <<- union(copies, intersect(incoming, written))
      return(bound)
    }
    current
  }

  bound <- character()
  for (stmt in stmts) {
    bound <- visit(stmt, bound)
  }
  copies
}
