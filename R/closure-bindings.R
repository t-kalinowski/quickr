# A straight-line assignment can read an argument or capture and introduce
# a local afterwards. Find the first statement that can introduce a local
# when a later read may need either binding.
control_flow_locals <- function(stmts, incoming, scope) {
  # 'first' includes assignments encountered on other paths. The flow at a
  # point contains only assignments that hold on every path reaching it.
  first <- list()
  reads <- copies <- character()

  # NULL means no path. character() means a reachable path with no locals.
  join <- function(a, b) {
    if (is.null(a)) {
      return(b)
    }
    if (is.null(b)) {
      return(a)
    }
    intersect(a, b)
  }

  bind <- function(lhs, flow) {
    if (is_call(lhs, "[")) {
      visit(lhs, flow)
      lhs <- lhs[[2L]]
    }
    if (is.symbol(lhs)) {
      name <- as.character(lhs)
      if (is.null(first[[name]])) {
        first[[name]] <<- at
      }
      flow$bound <- union(flow$bound, name)
    }
    flow
  }

  visit_loop <- function(expr, op, flow) {
    if (op == "for") {
      # The iterable runs once, before assigning the loop variable.
      paths <- for_body_paths(expr, scope, incoming, names(first))
      flow <- visit(expr[[3L]], flow)
      enters <- paths$enters
      repeats <- paths$repeats
    } else {
      enters <- op == "repeat" || identical(unwrap_parens(expr[[2L]]), TRUE)
      repeats <- TRUE
    }

    # Each loop consumes its own break and next paths. The condition of a
    # while loop, unlike a for source, can read a previous iteration's write.
    before <- length(reads)
    body <- list(bound = flow$bound)
    if (op == "for") {
      body <- bind(expr[[2L]], body)
      body <- visit(expr[[4L]], body)
    } else {
      for (i in seq_along(expr)[-1L]) {
        body <- visit(expr[[i]], body)
      }
    }
    back <- join(body$bound, body$nexts)
    if (repeats && !is.null(back)) {
      earlier <- utils::tail(reads, length(reads) - before)
      copies <<- union(copies, intersect(earlier, names(first)))
    }

    # A for loop also exits by exhausting its source. A repeat loop and
    # while (TRUE) can only reach the following statement through break.
    after <- body$breaks
    if (op == "for") {
      after <- join(after, back)
    }
    if (!enters) {
      after <- join(after, flow$bound)
    }
    flow$bound <- after
    flow
  }

  visit <- function(expr, flow) {
    if (is.null(flow$bound) || is_missing(expr)) {
      return(flow)
    }
    if (is.symbol(expr)) {
      name <- as.character(expr)
      if (name %in% names(incoming) && !name %in% flow$bound) {
        reads <<- c(reads, name)
        if (!is.null(first[[name]])) copies <<- union(copies, name)
      }
    }
    if (!is.call(expr) || is_function_call(expr)) {
      return(flow)
    }

    op <- if (is.symbol(expr[[1L]])) as.character(expr[[1L]]) else ""
    if (op == "if") {
      flow <- visit(expr[[2L]], flow)
      yes <- visit(expr[[3L]], flow)
      no <- if (length(expr) == 4L) visit(expr[[4L]], flow) else flow
      return(list(
        bound = join(yes$bound, no$bound),
        breaks = join(yes$breaks, no$breaks),
        nexts = join(yes$nexts, no$nexts)
      ))
    }
    if (op %in% c("break", "next")) {
      exit <- if (op == "break") "breaks" else "nexts"
      flow[[exit]] <- join(flow[[exit]], flow$bound)
      flow$bound <- NULL
      return(flow)
    }
    if (op %in% c("for", "while", "repeat")) {
      return(visit_loop(expr, op, flow))
    }
    if (op %in% c("<-", "=", "<<-")) {
      flow <- visit(expr[[3L]], flow)
      lhs <- expr[[2L]]
      if (op != "<<-") {
        return(bind(lhs, flow))
      }
      # A superassignment always writes the host. Only the indices and
      # RHS use ordinary lookup, even after a local write.
      if (is_call(lhs, "[")) {
        for (i in seq_along(lhs)[-c(1L, 2L)]) {
          visit(lhs[[i]], flow)
        }
      }
      return(flow)
    }
    for (i in seq_along(expr)[-1L]) {
      flow <- visit(expr[[i]], flow)
    }
    flow
  }

  flow <- list(bound = character())
  for (at in seq_along(stmts)) {
    flow <- visit(stmts[[at]], flow)
  }
  first[intersect(names(first), copies)]
}

# A loop can establish a local on every path to the next statement.
# A separate question is whether a read can see a previous iteration.
for_body_paths <- function(loop, scope, incoming, assigned) {
  unknown <- list(enters = FALSE, repeats = TRUE)
  # Local functions in this procedure have yet to be lowered.
  if (any(all.names(loop[[3L]]) %in% assigned)) {
    return(unknown)
  }
  .[source, reverse, kind] <- resolve_for_source(loop[[3L]], scope)
  if (kind != "values") {
    # A source diagnostic belongs to the loop statement. Reporting it
    # here would discard preceding effects in a lazy closure.
    info <- tryCatch(
      seq_like_parse(kind, as.list(source)[-1L], scope),
      error = function(e) NULL
    )
    if (is.null(info)) return(unknown)
  }
  range <- kind %in% c(":", "seq")
  n <- if (range) {
    info$len_expr
  } else if (kind == "seq_len") {
    unwrap_parens(info$n)
  } else {
    # A named array and seq_along() over it have the same length.
    if (kind == "seq_along") {
      source <- unwrap_parens(info$arg)
    }
    var <- if (is.symbol(source)) incoming[[as.character(source)]]
    if (!is.null(var) && !is.null(var@mode)) known_dims_product(var@dims)
  }
  known <- is_scalar_integerish(n)
  list(
    enters = range || (known && n > 0L),
    repeats = !known || n > 1L
  )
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
    # A nearer argument can hide root storage with the same R name.
    binding <- scope_variable_binding(name, scope)
    host <- binding$scope[[binding$name]]
    # A resize before the first assignment also invalidates an automatic
    # array whose extent was taken on procedure entry.
    deferred <- is_deferred_local(host)
    start <- if (deferred) 1L else copies[[name]]
    if (capture_can_change(stmts, start, scope)) {
      local <- make_shadow_fortran_name(scope, host@name)
      storage <- make_shadow_fortran_name(scope, host@name, "__copy_")
      scope_reserve_fortran_name(scope, storage)
      scope[[name]] <- Variable(
        mode = host@mode,
        dims = storage_dimension_view(host)@dims,
        name = local,
        r_name = name,
        logical_as_int = logical_as_int(host),
        capture_storage = CaptureStorage(
          name = storage,
          host = host@name,
          deferred = deferred
        )
      )
      if (!deferred) {
        inits <- c(inits, glue("{local} => {host@name}"))
      }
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

# Reallocation invalidates a pointer into the host, including when a
# sibling procedure resizes it. Until the first write, associate at the
# read site. Only private storage has a lifetime we can query safely.
read_capture <- function(var, scope, hoist) {
  storage <- var@capture_storage
  if (is.null(storage) || !storage@deferred) {
    return(invisible())
  }
  associate <- glue(
    "if (.not. allocated({storage@name})) {var@name} => {storage@host}"
  )
  if (openmp_shares_captures(scope)) {
    register_openmp_capture_read(scope, var@r_name, associate)
  } else {
    hoist$emit(associate)
  }
}

copy_capture <- function(var, flag = NULL) {
  local <- var@name
  capture <- var@capture_storage
  storage <- capture@name
  bound <- if (capture@deferred) {
    glue("allocated({storage})")
  } else {
    glue("associated({local}, {storage})")
  }
  source <- if (capture@deferred) capture@host else local
  # A parallel region needs the previous association when it exits.
  str_flatten_lines(
    if (!is.null(flag)) glue("{flag} = {bound}"),
    glue(
      "if (.not. {flag %||% bound}) then
         {storage} = {source}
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
  if (openmp_shares_captures(scope)) {
    flag <- register_openmp_capture_write(scope, var)
    return(str_flatten_lines(glue("{flag} = .true."), code))
  }
  str_flatten_lines(copy_capture(var), code)
}
