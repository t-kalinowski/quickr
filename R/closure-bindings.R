# A straight-line assignment can read an argument or capture and introduce
# a local afterwards. Find the first statement that can introduce a local
# when a later read may need either binding.
control_flow_locals <- function(stmts, incoming, scope) {
  # 'bound' contains definite assignments along the current path.
  # 'first' also includes assignments visited on other paths.
  first <- list()
  reads <- copies <- character()
  visit <- function(expr, bound) {
    if (is_missing(expr)) {
      return(bound)
    }
    if (is.symbol(expr)) {
      name <- as.character(expr)
      if (name %in% names(incoming) && !name %in% bound) {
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
      must_run <- op == "for" &&
        for_body_must_run(expr, scope, incoming, names(first))
      current <- visit(expr[[3L]], bound)
      lhs <- expr[[2L]]
      if (is_call(lhs, "[")) {
        visit(lhs, current)
        lhs <- lhs[[2L]]
      }
      if (is.symbol(lhs)) {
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
      after <- visit(expr[[4L]], current)
      if (must_run) {
        bound <- after
      }
    } else {
      before <- length(reads)
      current <- bound
      for (i in seq_along(expr)[-1L]) {
        current <- visit(expr[[i]], current)
      }
    }

    if (op %in% c("for", "while", "repeat")) {
      # A read before a definite assignment can see a previous iteration's
      # write, even when the loop might execute zero times.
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

# Only carry definite assignments past a loop when we know the body
# runs through. Local functions in this procedure have yet to be lowered,
# so a previously assigned name cannot be assumed to be a builtin here.
for_body_must_run <- function(loop, scope, incoming, assigned) {
  if (
    any(all.names(loop[[3L]]) %in% assigned) ||
      any(c("break", "next") %in% all.names(loop[[4L]]))
  ) {
    return(FALSE)
  }
  .[source, reverse, kind] <- resolve_for_source(loop[[3L]], scope)
  if (kind %in% c(":", "seq")) {
    return(TRUE)
  }
  if (kind != "values" && length(source) == 2L) {
    source <- unwrap_parens(source[[2L]])
  }
  if (kind == "seq_len") {
    return(is_scalar_integerish(source) && source > 0L)
  }
  # A named array and seq_along() over that array have the same length.
  var <- if (is.symbol(source)) incoming[[as.character(source)]]
  !is.null(var) &&
    !is.null(var@mode) &&
    isTRUE(known_dims_product(var@dims) > 0)
}

# A host can change through a superassignment or a local procedure call.
# Earlier changes are visible to an ordinary copy at the first statement
# that can bind a local. Later changes may require lookup at run time.
capture_can_change <- function(stmts, at, scope) {
  writes <- c("<<-", "[<<-")
  remaining <- all.names(as.expression(stmts[at:length(stmts)]), unique = TRUE)
  if (any(writes %in% remaining)) {
    return(TRUE)
  }
  root <- scope_root(scope)
  any(writes %in% all.names(body(scope_closure(root)))) &&
    ("function" %in%
      all.names(as.expression(stmts)) ||
      any(map_lgl(remaining, \(nm) inherits(scope[[nm]], LocalClosure))))
}

bind_captures <- function(stmts, copies, scope) {
  inits <- targets <- character()
  # Insert backwards so statement numbers and directives stay valid.
  for (name in rev(names(copies))) {
    if (capture_can_change(stmts, copies[[name]], scope)) {
      host <- scope_root(scope)[[name]]
      local <- make_shadow_fortran_name(scope, host@name)
      storage <- make_shadow_fortran_name(scope, host@name, "__copy_")
      scope_reserve_fortran_name(scope, storage)
      scope[[name]] <- Variable(
        mode = host@mode,
        dims = storage_dimension_view(host)@dims,
        name = local,
        r_name = name,
        logical_as_int = logical_as_int(host),
        capture_storage = storage
      )
      inits <- c(inits, glue("{local} => {host@name}"))
      targets <- c(targets, host@name)
      next
    }
    # A stable capture needs one ordinary copy, outside the control flow.
    symbol <- as.symbol(name)
    at <- copies[[name]] - 1L
    while (at > 0L && is_call(stmts[[at]], "declare")) {
      at <- at - 1L
    }
    stmts <- append(stmts, list(call("<-", symbol, symbol)), after = at)
  }
  list(stmts = stmts, inits = inits, targets = targets)
}

copy_capture <- function(var, flag = NULL) {
  local <- var@name
  storage <- var@capture_storage
  bound <- glue("associated({local}, {storage})")
  # A parallel region needs the previous association when it exits.
  str_flatten_lines(
    if (!is.null(flag)) glue("{flag} = {bound}"),
    glue(
      "if (.not. {flag %||% bound}) then
         {storage} = {local}
         {local} => {storage}
       end if"
    )
  )
}

# Reads and writes use the same designator, including when checking for
# an aliased destination. Detach only when the first write actually runs.
local_write <- function(var, code, scope) {
  if (is.null(var@capture_storage)) {
    return(code)
  }
  if (scope_in_openmp(scope)) {
    flag <- register_openmp_capture(scope, var)
    return(str_flatten_lines(glue("{flag} = .true."), code))
  }
  str_flatten_lines(copy_capture(var), code)
}
