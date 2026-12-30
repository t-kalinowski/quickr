# Facts about the supported subset, shared by the consumers below. Handlers
# still own argument matching, translation and type checks. An unlisted call
# gets no early arity check and no permission to evaluate it eagerly.
builtin_facts <- local({
  group <- function(ops, arity = NULL, minimum = NULL, kind = "other") {
    facts <- list(
      arity = arity,
      minimum = minimum,
      kind = kind,
      pure = kind %in% c("group", "logical", "comparison", "arithmetic")
    )
    setNames(rep(list(facts), length(ops)), ops)
  }

  c(
    group("(", 1L, kind = "group"),
    group("!", 1L, kind = "logical"),
    group(c("&", "|"), 2L, kind = "logical"),
    group(c("&&", "||"), 2L, kind = "short_circuit"),
    group(c("<", "<=", ">", ">=", "==", "!="), 2L, kind = "comparison"),
    group(c("+", "-"), 1:2, kind = "arithmetic"),
    group("*", 2L, kind = "arithmetic"),
    group("abs", 1L, kind = "arithmetic"),
    # These unary intrinsics can fail when the Fortran compiler folds
    # their operands. Keep the operation at runtime, even in a lazy branch.
    group(
      c("asin", "acos", "sqrt", "exp", "log", "log10"),
      1L,
      kind = "domain"
    ),
    group(
      c("sin", "cos", "tan", "tanh", "atan", "floor", "ceiling", "trunc"),
      1L
    ),
    group(c("Re", "Im", "Mod", "Arg", "Conj", "as.double", "as.integer"), 1L),
    group(
      c("cat", "chol2inv", "dim", "drop", "is.null", "length", "ncol", "nrow"),
      1L
    ),
    group(
      c("print", "rev", "seq_along", "seq_len", "t", "which.max", "which.min"),
      1L
    ),
    group(c("$", "/", "^", "%%", "%/%", "%*%", "%o%", ":", "rep.int"), 2L),
    group("array", 2:3),
    group("ifelse", 3L),
    group(
      c("cbind", "rbind", "crossprod", "tcrossprod", "solve", "chol"),
      minimum = 1L
    ),
    group(c("outer", "qr.solve", "forwardsolve", "backsolve"), minimum = 2L),
    group(c("sum", "prod"), kind = "reduction")
  )
})

# The same precedence as dispatch. A local function named abs, for example,
# has none of the properties of the builtin.
is_builtin_call <- function(e, ops, scope) {
  is.call(e) &&
    is.symbol(e[[1L]]) &&
    as.character(e[[1L]]) %in% ops &&
    is.null(resolve_local_closure(e[[1L]], scope))
}

builtin_call_facts <- function(e, scope) {
  if (is_builtin_call(e, names(builtin_facts), scope)) {
    builtin_facts[[as.character(e[[1L]])]]
  }
}

# Check each call when lowering reaches it. An earlier operand can emit
# effects before the error and a short-circuit can skip this call entirely.
check_lazy_builtin_arity <- function(op, n) {
  facts <- builtin_facts[[op]]
  allowed <- facts$arity
  minimum <- facts$minimum
  words <- c("zero", "one", "two", "three")
  if (!is.null(minimum) && n < minimum) {
    expected <- paste0(
      "at least ",
      words[[minimum + 1L]],
      " argument",
      if (minimum == 1L) "" else "s"
    )
  } else if (!is.null(allowed) && !n %in% allowed) {
    expected <- if (length(allowed) == 1L) {
      paste0(
        "exactly ",
        words[[allowed + 1L]],
        " argument",
        if (allowed == 1L) "" else "s"
      )
    } else {
      paste0(str_flatten(words[allowed + 1L], " or "), " arguments")
    }
  } else {
    return(invisible(NULL))
  }
  stop("`", op, "` requires ", expected, call. = FALSE)
}

# Selections and default arguments require the conservative policy. A
# supplied closure argument can admit more calls with a local proof.
r2f_expression_is_pure <- function(e, scope, allow = NULL) {
  if (is.symbol(e)) {
    var <- get0(as.character(e), scope)
    return(!inherits(var, Variable) || is.null(var@optional_dummy))
  }
  if (is.atomic(e) || is.null(e)) {
    return(TRUE)
  }
  facts <- builtin_call_facts(e, scope)
  if (is.null(facts)) {
    return(FALSE)
  }
  args <- as.list(e)[-1L]
  if (
    !facts$pure &&
      (is.null(allow) || !allow(as.character(e[[1L]]), args, facts, scope))
  ) {
    return(FALSE)
  }
  all(vapply(args, r2f_expression_is_pure, logical(1L), scope, allow))
}
