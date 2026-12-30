# Parallel/OpenMP helpers for quickr declarations and codegen.

scope_in_openmp <- function(scope) {
  !is.null(scope_state(scope)$openmp)
}

# A loop with at most one iteration has no competing worker. It can
# associate and detach a capture at the exact read or write, even in OpenMP.
openmp_shares_captures <- function(scope) {
  !is.null(scope_state(scope)$openmp$captures)
}

# Parallel iterations must be independent. Private copies do not reproduce
# serial accumulation. Enclosing scalar accumulators are checked separately.
register_openmp_private <- function(scope, name) {
  stopifnot(is_string(name))
  state <- scope_state(scope)
  if (!is.null(state$openmp)) {
    state$openmp$private <- union(state$openmp$private, name)
  }
  invisible()
}

# A worker must see writes to the host during its iteration. Prepare the
# shared pointer once before the region, keeping its current association.
register_openmp_capture_read <- function(scope, name, associate) {
  state <- scope_state(scope)
  if (is.null(state$openmp$captures[[name]])) {
    state$openmp$captures[[name]] <- list(before = associate)
  }
}

# A local write replaces any read-only preparation for this binding.
# Copy once before the loop and reduce whether any worker wrote the copy.
register_openmp_capture_write <- function(scope, var) {
  state <- scope_state(scope)
  name <- var@r_name
  if (is.null(state$openmp$captures[[name]]$flag)) {
    flag <- scope_unique_var(scope, "logical")@name
    capture <- var@capture_storage
    restore <- if (capture@deferred) {
      glue("deallocate({capture@name})")
    } else {
      glue("{var@name} => {capture@host}")
    }
    state$openmp$captures[[name]] <- list(
      flag = flag,
      before = copy_capture(var, flag),
      after = glue("if (.not. {flag}) {restore}")
    )
  }
  state$openmp$captures[[name]]$flag
}

# Save the entry bindings before translation adds or updates loop locals.
openmp_entry_scalars <- function(body, loop_var, scope) {
  names <- setdiff(all.vars(body), loop_var)
  vars <- lapply(names, get0, envir = scope)
  scalars <- vapply(
    vars,
    function(var) {
      if (inherits(var, Variable) && passes_as_scalar(var)) var@name else ""
    },
    character(1L)
  )
  names(scalars) <- names
  scalars[nzchar(scalars)]
}

# Detect direct read/modify/write updates to scalars that already existed at
# entry to the region. This deliberately does not infer reductions or prove
# independence of arrays, fresh loop locals, or multi-statement dependencies.
check_openmp_accumulators <- function(body, scalars, private = character()) {
  scalars <- scalars[!scalars %in% private]
  if (!length(scalars)) {
    return(invisible())
  }

  reads <- function(expr, name) {
    if (is_missing(expr)) {
      return(FALSE)
    }
    if (is.symbol(expr)) {
      return(identical(as.character(expr), name))
    }
    if (!is.call(expr) || is_function_call(expr) || is_call(expr, "declare")) {
      return(FALSE)
    }
    any(vapply(as.list(expr)[-1L], reads, logical(1L), name = name))
  }

  inspect <- function(expr) {
    if (!is.call(expr) || is_function_call(expr) || is_call(expr, "declare")) {
      return(invisible())
    }
    callable <- unwrap_parens(expr[[1L]])
    if (
      (identical(callable, quote(`<-`)) || identical(callable, quote(`=`))) &&
        is.symbol(expr[[2L]])
    ) {
      name <- as.character(expr[[2L]])
      if (name %in% names(scalars) && reads(expr[[3L]], name)) {
        stop(
          "parallel()/omp() does not support shared scalar accumulator `",
          name,
          "`. Use a serial loop for accumulation; parallel reductions are not yet supported.",
          call. = FALSE
        )
      }
    }
    for (arg in as.list(expr)[-1L]) {
      if (!is_missing(arg)) {
        inspect(arg)
      }
    }
    invisible()
  }
  inspect(body)
}

# Generated procedures access captured storage through host association, even
# when the caller uses an OpenMP private copy. Any captured scalar write can
# race; the existing binding-based effect summary also includes nested calls.
check_openmp_captured_writes <- function(writes, captures = NULL) {
  for (binding in writes) {
    # The first local edit copies the entire enclosing array. Even writes
    # to different indices can change what another iteration copies.
    if (!is.null(captures[[binding$name]]$flag)) {
      stop(
        "parallel()/omp() cannot write both the local and enclosing `",
        binding$name,
        "` in a loop that may repeat. Use a serial loop.",
        call. = FALSE
      )
    }
    var <- get0(binding$name, binding$scope, inherits = FALSE)
    if (inherits(var, Variable) && passes_as_scalar(var)) {
      stop(
        "parallel()/omp() cannot write captured scalar `",
        binding$name,
        "`. Use a serial loop or a callback-local variable.",
        call. = FALSE
      )
    }
  }
  invisible()
}

openmp_abort <- function(message, class = "quickr_openmp_error") {
  stop(
    structure(
      list(message = message, call = sys.call(-1)),
      class = c(class, "error", "condition")
    )
  )
}

is_parallel_decl_call <- function(e) {
  is.call(e) &&
    is.symbol(e[[1L]]) &&
    as.character(e[[1L]]) %in% c("parallel", "omp")
}

parse_parallel_decl <- function(e) {
  stopifnot(is_parallel_decl_call(e))
  args <- as.list(e)[-1L]
  if (length(args)) {
    stop(
      as.character(e[[1L]]),
      "() does not accept arguments yet.",
      call. = FALSE
    )
  }
  list(backend = "omp", source = as.character(e[[1L]]))
}

unwrap_parens <- function(x) {
  while (is_call(x, quote(`(`)) && length(x) == 2L) {
    x <- x[[2L]]
  }
  x
}

is_parallel_target_stmt <- function(stmt) {
  if (!is.call(stmt)) {
    return(FALSE)
  }
  if (identical(stmt[[1L]], quote(`for`))) {
    return(TRUE)
  }
  if (
    identical(stmt[[1L]], quote(`<-`)) ||
      identical(stmt[[1L]], quote(`=`))
  ) {
    if (length(stmt) < 3L) {
      return(FALSE)
    }
    rhs <- unwrap_parens(stmt[[3L]])
    return(is_sapply_call(rhs))
  }
  FALSE
}

take_parallel <- function(hoist) {
  directive <- hoist$parallel
  hoist$parallel <- NULL
  directive
}

stop_parallel_target <- function() {
  stop(
    "parallel()/omp() must be followed by a for-loop or sapply() assignment.",
    call. = FALSE
  )
}

openmp_parallel_do <- function(private = NULL) {
  if (is.null(private) || !length(private)) {
    return("!$omp parallel do")
  }
  private <- unique(as.character(private))
  glue("!$omp parallel do private({str_flatten_commas(private)})")
}

openmp_parallel_end <- function() "!$omp end parallel do"

openmp_directives <- function(parallel, private = NULL, captures = NULL) {
  if (is.null(parallel)) {
    return(list(prefix = NULL, suffix = NULL))
  }
  if (!identical(parallel$backend, "omp")) {
    stop("unsupported parallel backend: ", parallel$backend, call. = FALSE)
  }
  prefix <- openmp_parallel_do(private = private)
  suffix <- openmp_parallel_end()
  if (length(captures)) {
    writes <- keep(captures, \(capture) !is.null(capture$flag))
    if (length(writes)) {
      flags <- str_flatten_commas(map_chr(writes, `[[`, "flag"))
      prefix <- glue("{prefix} reduction(.or.: {flags})")
      suffix <- str_flatten_lines(suffix, map_chr(writes, `[[`, "after"))
    }
    prefix <- str_flatten_lines(map_chr(captures, `[[`, "before"), prefix)
  }
  list(prefix = prefix, suffix = suffix)
}

openmp_fflags <- function() {
  env_flags <- trimws(Sys.getenv("QUICKR_OPENMP_FFLAGS", ""))
  if (nzchar(env_flags)) {
    return(env_flags)
  }

  # SHLIB_OPENMP_* are Make macros, not supported R CMD config variables.
  fc <- quickr_cached_r_cmd_config_value("FC")
  if (grepl("(gfortran|flang)", fc, ignore.case = TRUE)) {
    return("-fopenmp")
  }

  ""
}

openmp_link_flags <- function(fflags = openmp_fflags()) {
  env_flags <- trimws(Sys.getenv("QUICKR_OPENMP_LIBS", ""))
  if (nzchar(env_flags)) {
    return(env_flags)
  }

  cc <- quickr_cached_r_cmd_config_value("CC")
  if (nzchar(fflags) && !grepl("clang", cc, ignore.case = TRUE)) {
    return(fflags)
  }

  fc <- quickr_cached_r_cmd_config_value("FC")
  if (grepl("gfortran", fc, ignore.case = TRUE)) {
    compiler <- strsplit(fc, "\\s+")[[1L]][[1L]]
    libname <- if (identical(Sys.info()[["sysname"]], "Darwin")) {
      "libgomp.dylib"
    } else {
      paste0("libgomp", .Platform$dynlib.ext)
    }
    path <- tryCatch(
      suppressWarnings(system2(
        compiler,
        paste0("-print-file-name=", libname),
        stdout = TRUE,
        stderr = TRUE
      )),
      error = function(e) character()
    )
    status <- attr(path, "status")
    if (!is.null(status)) {
      return("")
    }
    path <- trimws(paste(path, collapse = " "))
    if (!nzchar(path) || identical(path, libname)) {
      return("")
    }
    return(paste0("-L", dirname(path), " -lgomp"))
  }

  ""
}

openmp_makevars_lines <- function() {
  fflags <- openmp_fflags()
  if (!nzchar(fflags)) {
    openmp_abort(
      paste(
        "OpenMP was requested but no OpenMP flags were found for this toolchain.",
        "Set QUICKR_OPENMP_FFLAGS to your compiler's OpenMP flags.",
        sep = "\n"
      ),
      class = "quickr_openmp_unavailable"
    )
  }
  libs <- openmp_link_flags(fflags = fflags)
  if (!nzchar(libs)) {
    openmp_abort(
      paste(
        "OpenMP was requested but no OpenMP linker flags were found.",
        "Set QUICKR_OPENMP_LIBS to your linker OpenMP flags.",
        sep = "\n"
      ),
      class = "quickr_openmp_unavailable"
    )
  }
  c(
    paste("PKG_FFLAGS +=", fflags),
    paste("PKG_LIBS +=", libs)
  )
}
