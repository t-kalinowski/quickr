logical_as_int <- function(var) {
  stopifnot(inherits(var, Variable))
  identical(var@mode, "logical") && isTRUE(var@logical_as_int)
}

iso_c_binding_symbols <- function(
  vars,
  body_code = "",
  logical_is_c_int = logical_as_int,
  uses_rng = FALSE,
  include_errors = FALSE
) {
  stopifnot(is.list(vars), is_string(body_code), is.function(logical_is_c_int))

  # Native logical values need no C bindings; retain a vector for the sort.
  used_iso_bindings <- unique(unlist(
    use.names = FALSE,
    lapply(vars, function(var) {
      stopifnot(inherits(var, Variable))
      list(
        switch(
          var@mode,
          double = "c_double",
          integer = var@integer_kind,
          complex = "c_double_complex",
          logical = if (isTRUE(logical_is_c_int(var))) "c_int",
          raw = "c_int8_t",
          stop("unrecognized kind: ", format(var))
        ),
        lapply(var@dims, function(size) {
          syms <- all.vars(size)
          c(
            if ("quickr_storage_dim" %in% all.names(size)) "c_ptrdiff_t",
            if (any(grepl("__len_$", syms))) "c_ptrdiff_t",
            if (any(grepl("__dim_[0-9]+_$", syms))) "c_int"
          )
        })
      )
    })
  )) %||%
    character()

  # check for literal kinds used in the body
  if (grepl("\\b[0-9]+_c_int\\b", body_code)) {
    used_iso_bindings <- union(used_iso_bindings, "c_int")
  }
  if (grepl("\\bc_int\\b", body_code)) {
    used_iso_bindings <- union(used_iso_bindings, "c_int")
  }
  if (grepl("\\b[0-9]+\\.[0-9]+_c_double\\b", body_code)) {
    used_iso_bindings <- union(used_iso_bindings, "c_double")
  }
  if (grepl("\\bc_double\\b", body_code)) {
    used_iso_bindings <- union(used_iso_bindings, "c_double")
  }
  if (grepl("\\bc_ptrdiff_t\\b", body_code)) {
    used_iso_bindings <- union(used_iso_bindings, "c_ptrdiff_t")
  }

  if (isTRUE(uses_rng)) {
    used_iso_bindings <- union(used_iso_bindings, "c_double")
  }

  if (isTRUE(include_errors)) {
    used_iso_bindings <- union(
      used_iso_bindings,
      c("c_char", "c_null_char")
    )
  }

  used_iso_bindings |>
    compact() |>
    unique() |>
    sort(method = "radix")
}

# Assumed-shape dummy arguments and deferred-shape locals both use
# colons for their axes. Only the latter need the allocatable attribute.
emit_decl_line <- function(var, scope, intent = NULL, shape = "explicit") {
  stopifnot(shape %in% c("explicit", "assumed", "deferred"))
  type <- switch(
    var@mode,
    double = "real(c_double)",
    integer = glue("integer({var@integer_kind})"),
    complex = "complex(c_double_complex)",
    logical = if (logical_as_int(var)) "integer(c_int)" else "logical",
    raw = "integer(c_int8_t)",
    stop("unrecognized kind: ", format(var))
  )

  dims <- if (!passes_as_scalar(var)) {
    axes <- switch(
      shape,
      explicit = dims2f(var@dims, scope),
      assumed = ,
      deferred = str_flatten_commas(rep(":", var@rank))
    )
    sprintf("(%s)", axes)
  }
  allocatable <- if (
    shape != "assumed" && !is.null(dims) && grepl(":", dims, fixed = TRUE)
  ) {
    if (identical(intent, "intent(in out)")) {
      stop("all input and output vars must have a fully defined shape")
    }
    "allocatable"
  }
  name <- var@name
  comment <- if (var@mode == "logical") " ! logical"

  glue(
    '{str_flatten_commas(type, intent, allocatable)} :: {name}{dims}{comment}',
    .null = ""
  )
}

emit_local_decls <- function(vars, scope) {
  map_chr(vars, function(var) {
    # A deferred local needs a colon for every axis even if just one
    # extent is unknown. Its assignment supplies the shape.
    shape <- if (
      is_deferred_local(var) ||
        block_tmp_allocatable(var, scope) ||
        needs_local_extent(var@dims)
    ) {
      "deferred"
    } else {
      "explicit"
    }
    if (is.null(var@capture_storage)) {
      return(emit_decl_line(var, scope, shape = shape))
    }
    pointer <- if (passes_as_scalar(var)) "pointer" else "pointer, contiguous"
    local <- emit_decl_line(var, scope, pointer, "assumed")
    if (var@capture_storage@deferred) {
      shape <- "deferred"
    }
    var@name <- var@capture_storage@name
    str_flatten_lines(local, emit_decl_line(var, scope, "target", shape))
  })
}

emit_block <- function(decls, stmts) {
  decls <- unlist(decls, use.names = FALSE)
  stmts <- unlist(stmts, use.names = FALSE)
  glue::trim(glue(
    "
    block
    {indent(str_flatten_lines(decls, \"\", stmts))}
    end block
    "
  ))
}

subroutine_declaration <- function(var, scope, inputs, outputs) {
  name <- var@r_name %||% var@name
  input <- name %in% inputs
  output <- name %in% outputs || (input && var@modified)
  intent <- if (input && output) {
    "intent(in out)"
  } else if (input) {
    "intent(in)"
  } else if (output) {
    "intent(out)"
  }

  # A local declared with NA axes has no size arguments supplying its
  # extents. Its assignment provides storage, even for a large array.
  heap <- is.null(intent) && subroutine_local_allocatable(var, scope)
  shape <- if (heap || (is.null(intent) && is_deferred_local(var))) {
    "deferred"
  } else {
    "explicit"
  }

  list(
    code = emit_decl_line(var, scope, intent, shape),
    allocation = if (heap && !var@allocate_at_write) {
      glue("allocate({var@name}({dims2f(var@dims, scope)}))")
    }
  )
}

# Sizes supplied by a formal parameter already have an argument. Check
# both its R name and its spelling in the generated Fortran.
subroutine_size_names <- function(args, inputs) {
  sizes <- unlist(
    lapply(args, function(var) {
      lapply(var@dims, all.names, functions = FALSE, unique = TRUE)
    }),
    use.names = FALSE
  )
  formals <- map_chr(args[inputs], \(var) var@name)
  setdiff(sizes %||% character(), c(inputs, formals))
}

subroutine_manifest <- function(scope, returns) {
  include_errors <- scope_uses_errors(scope)
  inputs <- names(formals(scope_closure(scope)))
  outputs <- unname(returns)
  bindings <- scope_vars(scope)
  args <- bindings[unique(c(inputs, outputs))]
  size_names <- subroutine_size_names(args, inputs)
  sizes <- lapply(size_names, function(name) {
    kind <- if (endsWith(name, "_len_")) "c_ptrdiff_t" else "c_int"
    glue("integer({kind}), intent(in), value :: {name}")
  })

  vars <- lapply(bindings, subroutine_declaration, scope, inputs, outputs)
  declarations <- map_chr(vars, \(var) var$code)
  # Emitted procedures can point at a host binding or alias it via a dummy.
  procedures <- unlist(scope_state(scope)$internal_procs, recursive = FALSE)
  targets <- unique(unlist(lapply(procedures, `[[`, "targets")))
  sections <- compact(list(
    sizes = sizes,
    error = if (include_errors) quickr_error_manifest_lines(),
    args = declarations[names(args)],
    locals = declarations[setdiff(names(vars), names(args))],
    targets = if (length(targets)) {
      glue("target :: {str_flatten_commas(targets)}")
    }
  ))
  manifest <- imap(sections, \(lines, category) {
    str_flatten_lines(paste("!", category), lines)
  }) |>
    str_flatten("\n\n")

  # The C wrapper and Fortran entry point share this argument order.
  # Sort size arguments independently of the current locale.
  signature <- unique(c(
    map_chr(args, \(var) var@name),
    sort(size_names, method = "radix"),
    if (include_errors) quickr_error_arg_names()
  ))
  list(
    declarations = str_flatten_lines(
      "! manifest start",
      manifest,
      "! manifest end"
    ),
    signature = signature,
    arguments = args,
    local_allocations = unlist(
      lapply(vars, \(var) var$allocation),
      use.names = FALSE
    )
  )
}


## fortran precedence order
##   ** (exp)
##   * /
##   + -
##
## R prededence order
##   ^
##   - +
##   %/% %%
##   * /

## generally, we just deparse() to convert an axis size.
## except for NA, which becomes ":"

dims2f_eval_base_env <- new.env(parent = emptyenv())
dims2f_eval_base_env[["("]] <- baseenv()[["("]]

# any call always evaluates to a string.
# every argument will be either:
# - NA  -> translates to ":"
# - a symbol -> translates to deparsed string
# - a call  ->

dims2f_eval_base_env[["+"]] <- function(e1, e2) glue("({e1} + {e2})")
dims2f_eval_base_env[["-"]] <- function(e1, e2) glue("({e1} - {e2})")
dims2f_eval_base_env[["*"]] <- function(e1, e2) glue("({e1} * {e2})")
# DBLE preserves double precision without needing c_double in declarations.
dims2f_eval_base_env[["/"]] <- function(e1, e2) glue("dble({e1}) / dble({e2})")
# dividing integers truncates towards 0
dims2f_eval_base_env[["%/%"]] <- function(e1, e2) glue("int({e1}) / int({e2})")
dims2f_eval_base_env[["%%"]] <- function(e1, e2) {
  glue("mod(int({e1}), int({e2}))")
}
dims2f_eval_base_env[["^"]] <- function(e1, e2) glue("({e1})**({e2})")
dims2f_eval_base_env[["abs"]] <- function(x) glue("abs({x})")
# Fortran INT() truncates toward zero, like as.integer() in R.
dims2f_eval_base_env[["as.integer"]] <- function(x) glue("int({x})")
dims2f_eval_base_env[["quickr_as_integer"]] <- dims2f_eval_base_env[[
  "as.integer"
]]
dims2f_eval_base_env[["quickr_storage_dim"]] <- function(
  name,
  axis,
  declared,
  at_use = FALSE
) {
  glue("size({name}, {axis}, kind=c_ptrdiff_t)")
}
dims2f_eval_base_env[["quickr_seq_length"]] <- function(from, to, by) {
  safe_by <- glue("merge(int({by}), 1, int({by}) /= 0)")
  glue("(abs((int({to}) - int({from})) / {safe_by}) + 1)")
}
dims2f_eval_base_env[["length"]] <- function(x) {
  if (is.symbol(x)) {
    glue("size({as.character(x)})")
  } else {
    glue("size({x})")
  }
}
dims2f_eval_base_env[["nrow"]] <- function(x) {
  if (is.symbol(x)) {
    glue("size({as.character(x)}, 1)")
  } else {
    glue("size({x}, 1)")
  }
}
dims2f_eval_base_env[["ncol"]] <- function(x) {
  if (is.symbol(x)) {
    glue("size({as.character(x)}, 2)")
  } else {
    glue("size({x}, 2)")
  }
}
dims2f_eval_base_env[["dim"]] <- function(x) x
dims2f_eval_base_env[["["]] <- function(x, i) {
  if (!is_wholenumber(i)) {
    stop("dim(x)[axis] requires integer axis")
  }
  if (is.symbol(x)) {
    glue("size({as.character(x)}, {as.integer(i)})")
  } else {
    glue("size({x}, {as.integer(i)})")
  }
}
dims2f_eval_base_env[["min"]] <- function(...) {
  args <- list(...)
  glue("min({str_flatten_commas(args)})")
}
dims2f_eval_base_env[["max"]] <- function(...) {
  args <- list(...)
  glue("max({str_flatten_commas(args)})")
}


resolve_storage_dims <- function(dims, visible) {
  stopifnot(is.list(dims), is.character(visible))
  visible <- tolower(visible)
  in_scope <- function(dim) {
    if (
      is_call(dim, "quickr_storage_dim") &&
        !tolower(dim[[2L]]) %in% visible
    ) {
      # A result can outlive the block or procedure storage that computed it.
      # Its declaration keeps the nearest dimension visible to its new owner.
      return(in_scope(dim[[4L]]))
    }
    if (is.call(dim)) {
      return(as.call(lapply(as.list(dim), in_scope)))
    }
    dim
  }
  lapply(dims, in_scope)
}

dims2f <- function(dims, scope) {
  if (
    !is.null(scope) &&
      any(vapply(
        dims,
        function(dim) "quickr_storage_dim" %in% all.names(dim),
        logical(1L)
      ))
  ) {
    vars <- scope_procedure_vars(scope)
    dims <- resolve_storage_dims(dims, map_chr(vars, \(var) var@name %||% ""))
    scope <- list2env(vars[!duplicated(names(vars))], parent = emptyenv())
  }
  syms <- unique(unlist(lapply(dims, \(d) if (is.language(d)) all.vars(d))))
  vars <- lapply(syms, function(sym) {
    scope_fortran_symbol(as.symbol(sym), scope)
  })
  names(vars) <- syms
  eval_env <- list2env(vars, parent = dims2f_eval_base_env)
  dims <- map_chr(dims, function(d) {
    d <- eval(d, eval_env)
    if (is.symbol(d)) {
      as.character(d)
    } else if (is_wholenumber(d)) {
      as.character(d)
    } else if (is_scalar_na(d)) {
      ":"
    } else if (is_string(d)) {
      d
    } else if (inherits(d, Variable)) {
      # a locally allocated var that is a return var
      if (!d@modified && d@is_arg) {
        return(d@name)
      }
      stop("unexpected axis size value")
    }
  })
  if (!length(dims) || identical(dims, "1")) {
    ""
  } else {
    str_flatten_commas(dims)
  }
}
