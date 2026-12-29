new_fortran_subroutine <- function(
  name,
  closure,
  parent = environment(closure)
) {
  check_fortran_subroutine_name_valid(name)
  source_names <- check_all_var_names_valid(closure)

  # Normalize the source before collecting return bindings. The stored
  # closure keeps the original declaration syntax for the R interface.
  body <- defuse_numeric_literals(body(closure)) |> ensure_last_expr_sym()
  base::body(closure) <- body
  returns <- closure_return_var_names(closure)
  is_list_return <- is_call(last(body), quote(list))
  scope <- new_scope(
    closure,
    parent,
    return_names = unique(unname(returns)),
    source_names = c(name, source_names)
  )

  # Only lowering sees the dimension symbols inserted for NA axes.
  stmts <- as.list(substitute_declared_sizes(body))[-1L]
  code <- compile_statements(drop_last(stmts), scope)$code

  for (arg_name in names(formals(closure))) {
    var <- get0(arg_name, scope)
    if (is.null(var) || !inherits(var, Variable)) {
      stop("arg not declared: ", arg_name)
    }
  }

  # Mark expanded outputs, including the individual components of an SVD.
  returns <- expand_return_names(returns, scope, is_list_return)
  for (return_name in unique(unname(returns))) {
    if (!is.null(var <- get0(return_name, scope))) {
      stopifnot(inherits(var, Variable))
      var@is_return <- TRUE
      if (identical(var@mode, "logical")) {
        var@logical_as_int <- TRUE
      }
      scope[[return_name]] <- var
    }
  }

  manifest <- subroutine_manifest(scope, returns)
  FortranSubroutine(
    emit_subroutine(name, scope, manifest, code),
    name = name,
    signature = manifest$signature,
    arguments = manifest$arguments,
    return_names = returns,
    returns_list = is_list_return || length(returns) > 1L,
    scope = scope,
    closure = closure
  )
}

emit_subroutine_body <- function(body, scope, allocations) {
  if (length(allocations)) {
    body <- str_flatten_lines(allocations, "", body)
  }

  entries <- c(
    lapply(scope_state(scope)$internal_procs, function(variants) {
      Map(emit_internal_subroutine, names(variants), variants)
    }) |>
      unlist(use.names = FALSE),
    if (scope_uses_errors(scope)) {
      quickr_error_helper_fortran(openmp = scope_uses_openmp(scope))
    }
  )
  if (!length(entries)) {
    return(indent(body))
  }
  contains <- str_flatten_lines("contains", indent(str_flatten_lines(entries)))
  str_flatten_lines(indent(body), "", indent(contains))
}

emit_subroutine <- function(name, scope, manifest, body) {
  uses_rng <- scope_uses_rng(scope)
  used_iso_bindings <- iso_c_binding_symbols(
    vars = scope_vars(scope),
    body_code = body,
    logical_is_c_int = function(var) var@name %in% manifest$signature,
    uses_rng = uses_rng,
    include_errors = scope_uses_errors(scope)
  )
  declarations <- manifest$declarations
  if (uses_rng) {
    rng_interface <- glue::trim(
      '
      interface
        function unif_rand() bind(c, name = "unif_rand") result(u)
          use iso_c_binding, only: c_double
          real(c_double) :: u
        end function unif_rand
      end interface
      '
    )

    declarations <- str_flatten_lines(declarations, "", rng_interface)
  }
  subroutine <- glue(
    "
subroutine {name}({str_flatten_commas(manifest$signature)}) {fortran_bind_clause(name)}
  use iso_c_binding, only: {str_flatten_commas(used_iso_bindings)}
  implicit none

{indent(declarations)}

{emit_subroutine_body(body, scope, manifest$local_allocations)}
end subroutine
    "
  )
  insert_fortran_line_continuations(glue::trim(subroutine))
}

check_fortran_subroutine_name_valid <- function(name) {
  if (!is_string(name) || !nzchar(name)) {
    stop("`name` must be a non-empty string.", call. = FALSE)
  }
  # Must be valid in:
  # - Fortran: used as the procedure name.
  # - C: used as the binding label and referenced from the C bridge.
  if (!grepl("^[A-Za-z][A-Za-z0-9_]*$", name)) {
    suggestion <- gsub("[^A-Za-z0-9_]", "_", name)
    if (!grepl("^[A-Za-z]", suggestion)) {
      suggestion <- paste0("quick_", suggestion)
    }
    stop(
      "Invalid `quick()` name: '",
      name,
      "'. The name must match the pattern '^[A-Za-z][A-Za-z0-9_]*$' ",
      "(letters, digits, underscore; starting with a letter). ",
      "Suggested name: '",
      suggestion,
      "'.",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

fortran_bind_clause <- function(name) {
  # Fortran is case-insensitive, but C symbol names are case-sensitive.
  # When `bind(c)` is used without an explicit `name=`, some toolchains
  # canonicalize the external symbol name (e.g., lowercase), which can cause
  # the C bridge to look up the wrong symbol for mixed-case procedure names.
  if (identical(name, tolower(name))) {
    return("bind(c)")
  }
  glue('bind(c, name = "{name}")')
}

insert_fortran_line_continuations <- function(
  code,
  preserve_attributes = TRUE
) {
  attrs_in <- attributes(code)

  code <- as.character(code)
  lines <- str_split_lines(code)
  lines <- trimws(lines, "right")

  if (any(too_long <- nchar(lines) > 132)) {
    split_long_fortran_line <- function(line, max_len = 132L) {
      if (nchar(line) <= max_len) {
        return(line)
      }
      too_long <- paste(
        "Too long line encountered.",
        "Please split long expressions into a sequence of smaller expressions."
      )
      continuation <- if (grepl("^!\\$omp\\b", line, ignore.case = TRUE)) {
        "!$omp& "
      } else {
        "& "
      }
      wrapped <- strwrap(
        line,
        width = max_len - 1L,
        prefix = continuation,
        initial = ""
      )
      if (length(wrapped) > 256L || any(nchar(wrapped) > max_len - 1L)) {
        stop(too_long)
      }
      paste0(wrapped, c(rep("&", length(wrapped) - 1L), ""))
    }

    # remove leading indentation
    lines[too_long] <- trimws(lines[too_long], "left")

    # OpenMP sentinels are directives, not trailing comments.
    code_lines <- too_long & !grepl("^!\\$omp\\b", lines, ignore.case = TRUE)
    lines[code_lines] <- sub("^(.*)!(.*)$", "!\\2\n\\1", lines[code_lines])
    lines <- str_split_lines(lines)

    lines <- unlist(lapply(lines, split_long_fortran_line), use.names = FALSE)
  }

  code <- str_flatten_lines(lines)
  if (preserve_attributes) {
    attributes(code) <- attrs_in
  }
  code
}
