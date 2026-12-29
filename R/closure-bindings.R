# A straight-line assignment can read an argument or capture and introduce
# a local afterwards. Find the first statement that can introduce a local
# when a later read may need either binding.
control_flow_locals <- function(stmts, incoming) {
  # 'bound' contains definite assignments along the current path.
  # 'first' also includes assignments visited on other paths.
  first <- list()
  reads <- copies <- character()
  visit <- function(expr, bound) {
    if (is.symbol(expr)) {
      name <- as.character(expr)
      if (name %in% incoming && !name %in% bound) {
        reads <<- c(reads, name)
        if (!is.null(first[[name]])) copies <<- union(copies, name)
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
      if (is.symbol(lhs) && as.character(lhs) %in% incoming) {
        name <- as.character(lhs)
        if (is.null(first[[name]])) {
          first[[name]] <<- at
        }
        current <- union(current, name)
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
      earlier <- utils::tail(reads, length(reads) - before)
      copies <<- union(copies, intersect(earlier, names(first)))
      return(bound)
    }
    current
  }

  bound <- character()
  for (at in seq_along(stmts)) {
    bound <- visit(stmts[[at]], bound)
  }
  first[intersect(names(first), copies)]
}

# A previous statement may have changed the captured value. Lower the
# ordinary assignment x <- x immediately before its first possible local
# write. Insert backwards so statement numbers and directives stay valid.
initialize_capture_copies <- function(stmts, copies) {
  for (name in rev(names(copies))) {
    symbol <- as.symbol(name)
    at <- copies[[name]] - 1L
    while (at > 0L && is_call(stmts[[at]], "declare")) {
      at <- at - 1L
    }
    stmts <- append(stmts, list(call("<-", symbol, symbol)), after = at)
  }
  stmts
}
