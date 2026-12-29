# r2f-logical.R
# Handlers for comparison and logical operators, plus is.null().

# ---- unary logical not ----

r2f_handlers[["!"]] <- function(args, scope, ..., hoist = NULL) {
  stopifnot(length(args) == 1L)
  x <- r2f(args[[1L]], scope, ..., hoist = hoist)
  if (x@value@mode != "logical") {
    stop(
      "'!' expects a logical value; numeric coercions not yet supported",
      call. = FALSE
    )
  }
  x <- booleanize_logical_as_int(x)
  Fortran(glue("(.not. {x})"), Variable("logical", x@value@dims))
}

register_r2f_handler(
  "is.null",
  function(args, scope, ...) {
    stopifnot(length(args) == 1L)
    arg <- args[[1L]]
    if (!is.symbol(arg)) {
      stop("is.null() is only supported on symbols", call. = FALSE)
    }
    var <- get0(as.character(arg), scope)
    if (!inherits(var, Variable) || is.null(var@optional_dummy)) {
      stop(
        "is.null() is only supported for optional arguments with NULL defaults",
        call. = FALSE
      )
    }
    Fortran(glue("(.not. present({var@optional_dummy}))"), Variable("logical"))
  }
)


lower_comparison_operands <- function(args, scope, op, ..., hoist = NULL) {
  .[left, right] <- lower_elementwise_operands(args, scope, ..., hoist = hoist)
  if (
    op %in%
      c("<", "<=", ">", ">=") &&
      "complex" %in% c(left@value@mode, right@value@mode)
  ) {
    stop("invalid comparison with complex values", call. = FALSE)
  }
  .[left, right] <- promote_arith_pair(left, right, "comparison")
  conform_elementwise_operands(
    left,
    right,
    hoist,
    scope,
    scalarize_one_by_one = FALSE
  )
}

r2f_handlers[["<"]] <- function(args, scope, ..., hoist = NULL) {
  .[left, right] <- lower_comparison_operands(
    args,
    scope,
    "<",
    ...,
    hoist = hoist
  )
  value <- infer_result_variable(left@value, right@value)
  value@mode <- "logical"
  Fortran(glue("({left} < {right})"), value)
}

r2f_handlers[["<="]] <- function(args, scope, ..., hoist = NULL) {
  .[left, right] <- lower_comparison_operands(
    args,
    scope,
    "<=",
    ...,
    hoist = hoist
  )
  value <- infer_result_variable(left@value, right@value)
  value@mode <- "logical"
  Fortran(glue("({left} <= {right})"), value)
}

r2f_handlers[[">"]] <- function(args, scope, ..., hoist = NULL) {
  .[left, right] <- lower_comparison_operands(
    args,
    scope,
    ">",
    ...,
    hoist = hoist
  )
  value <- infer_result_variable(left@value, right@value)
  value@mode <- "logical"
  Fortran(glue("({left} > {right})"), value)
}

r2f_handlers[[">="]] <- function(args, scope, ..., hoist = NULL) {
  .[left, right] <- lower_comparison_operands(
    args,
    scope,
    ">=",
    ...,
    hoist = hoist
  )
  value <- infer_result_variable(left@value, right@value)
  value@mode <- "logical"
  Fortran(glue("({left} >= {right})"), value)
}

r2f_handlers[["=="]] <- function(args, scope, ..., hoist = NULL) {
  .[left, right] <- lower_comparison_operands(
    args,
    scope,
    "==",
    ...,
    hoist = hoist
  )
  value <- infer_result_variable(left@value, right@value)
  value@mode <- "logical"
  Fortran(glue("({left} == {right})"), value)
}

r2f_handlers[["!="]] <- function(args, scope, ..., hoist = NULL) {
  .[left, right] <- lower_comparison_operands(
    args,
    scope,
    "!=",
    ...,
    hoist = hoist
  )
  value <- infer_result_variable(left@value, right@value)
  value@mode <- "logical"
  Fortran(glue("({left} /= {right})"), value)
}

lower_logical_operands <- function(args, scope, op, ..., hoist = NULL) {
  .[left, right] <- lower_elementwise_operands(args, scope, ..., hoist = hoist)
  for (operand in list(left, right)) {
    if (operand@value@mode != "logical") {
      stop(
        paste0("`", op, "` requires logical operands"),
        call. = FALSE
      )
    }
  }
  left <- booleanize_logical_as_int(left)
  right <- booleanize_logical_as_int(right)
  .[left, right] <- conform_elementwise_operands(
    left,
    right,
    hoist,
    scope,
    scalarize_one_by_one = FALSE
  )
  list(left, right)
}

r2f_handlers[["&"]] <- function(args, scope, ..., hoist = NULL) {
  .[left, right] <- lower_logical_operands(
    args,
    scope,
    "&",
    ...,
    hoist = hoist
  )
  value <- infer_result_variable(left@value, right@value)
  value@mode <- "logical"
  Fortran(glue("{left} .and. {right}"), value)
}

r2f_handlers[["|"]] <- function(args, scope, ..., hoist = NULL) {
  .[left, right] <- lower_logical_operands(
    args,
    scope,
    "|",
    ...,
    hoist = hoist
  )
  value <- infer_result_variable(left@value, right@value)
  value@mode <- "logical"
  Fortran(glue("{left} .or. {right}"), value)
}

# ---- scalar short-circuit operators: && and || ----

# && and || are R's *scalar* control operators: operands must be length 1
# (R errors otherwise), and the right operand is evaluated only when the
# left side does not already decide the answer.
check_short_circuit_operand <- function(
  x,
  op,
  hoist,
  scope,
  defer_error = FALSE
) {
  if (is.null(x@value) && nzchar(trimws(as.character(x)))) {
    # Statement-only handlers such as print() cannot supply an operand.
    # Reject their use here before their emitted statements can be discarded.
    stop(
      "`",
      op,
      "` does not support statement-only operands; use a separate statement",
      call. = FALSE
    )
  }
  if (is.null(x@value) || !identical(x@value@mode, "logical")) {
    message <- paste0("`", op, "` requires logical operands")
    if (!defer_error) {
      stop(message, call. = FALSE)
    }
    emit_quickr_error_if(".true.", message, hoist, scope)
    return(Fortran(".false.", Variable("logical")))
  }

  message <- paste0(
    "`",
    op,
    "` requires length-1 operands; use `",
    if (op == "&&") "&" else "|",
    "` for elementwise operations"
  )
  if (passes_as_scalar(x@value)) {
    return(booleanize_logical_as_int(x))
  }

  dims <- lapply(x@value@dims, r2size, scope = scope)
  length_known_bad <- any(vapply(
    dims,
    \(dim) is_wholenumber(dim) && !dim_is_one(dim),
    logical(1L)
  ))
  if (length_known_bad) {
    if (!defer_error) {
      stop(message, call. = FALSE)
    }
    emit_quickr_error_if(".true.", message, hoist, scope)
  }
  if (is.null(hoist)) {
    stop("internal error: `", op, "` requires hoist context", call. = FALSE)
  }

  if (isTRUE(x@logical_booleanized)) {
    tmp <- hoist$declare_tmp(mode = "logical", dims = x@value@dims)
    hoist$emit(glue("{tmp@name} = {x}"))
    x <- Fortran(tmp@name, tmp)
  } else {
    x <- hoist_unless_name(x, hoist)
  }

  if (
    !length_known_bad &&
      !all(vapply(dims, dim_is_one, logical(1L)))
  ) {
    emit_quickr_error_if(
      glue("size({x}, kind=c_ptrdiff_t) /= 1_c_ptrdiff_t"),
      message,
      hoist,
      scope
    )
  }
  idxs <- rep("1", x@value@rank)
  Fortran(
    glue("{x}({str_flatten_commas(idxs)})"),
    Variable("logical")
  )
}

# Fortran can evaluate both sides of .and. and .or. Only use that form
# when the right operand is scalar, logical and safe to evaluate eagerly.
# Arithmetic subexpressions inside a comparison can also be numeric.
is_eager_safe_condition <- function(e, scope, logical_only = TRUE) {
  modes <- if (logical_only) "logical" else c("logical", "integer", "double")
  if (is.symbol(e)) {
    var <- get0(as.character(e), scope)
    return(
      inherits(var, Variable) &&
        var@mode %in% modes &&
        (passes_as_scalar(var) ||
          var@rank > 0L && all(vapply(var@dims, dim_is_one, logical(1L))))
    )
  }
  if (is.atomic(e) && length(e) == 1L) {
    return(typeof(e) %in% modes && is.finite(e))
  }

  facts <- builtin_call_facts(e, scope)
  if (is.null(facts) || !(length(e) - 1L) %in% facts$arity) {
    return(FALSE)
  }
  if (logical_only && facts$kind == "arithmetic") {
    return(FALSE)
  }
  logical_args <- switch(
    facts$kind,
    group = logical_only,
    logical = ,
    short_circuit = TRUE,
    comparison = ,
    arithmetic = FALSE,
    return(FALSE)
  )
  all(vapply(
    as.list(e)[-1L],
    is_eager_safe_condition,
    logical(1L),
    scope,
    logical_args
  ))
}

# Bindings and compiler annotations must be separate statements. Function
# literals own their scopes, so their bodies do not affect this check.
has_current_scope_assignment <- function(e) {
  if (!is.call(e) || is_function_call(e)) {
    return(FALSE)
  }
  if (
    is.symbol(e[[1L]]) &&
      as.character(e[[1L]]) %in% c("<-", "=", "for", "declare")
  ) {
    return(TRUE)
  }
  any(vapply(as.list(e), has_current_scope_assignment, logical(1L)))
}

lower_short_circuit_operator <- function(
  args,
  scope,
  ...,
  hoist = NULL,
  request,
  defer_andor_error = FALSE
) {
  op <- request$op
  stopifnot(length(args) == 2L, op %in% c("&&", "||"))
  has_assignment <- vapply(args, has_current_scope_assignment, logical(1L))
  if (any(has_assignment)) {
    stop(
      "`",
      op,
      "` does not support assignment expressions or declarations; use separate statements",
      call. = FALSE
    )
  }

  # R always evaluates the left operand: its hoists stay unconditional.
  left <- r2f(
    args[[1L]],
    scope,
    ...,
    hoist = hoist,
    defer_andor_error = defer_andor_error
  )
  left <- check_short_circuit_operand(
    left,
    op,
    hoist,
    scope,
    defer_error = defer_andor_error
  )

  f <- if (op == "&&") ".and." else ".or."
  if (is_eager_safe_condition(args[[2L]], scope)) {
    # Fortran may evaluate both operands of .and./.or.; for a pure right
    # operand that is indistinguishable from short-circuiting, so keep
    # the compact infix form.
    right <- r2f(
      args[[2L]],
      scope,
      ...,
      hoist = hoist,
      defer_andor_error = defer_andor_error
    )
    right <- check_short_circuit_operand(
      right,
      op,
      hoist,
      scope,
      defer_error = defer_andor_error
    )
    return(Fortran(glue("{left} {f} {right}"), Variable("logical")))
  }

  # The right operand can error or have side effects; R reaches it only
  # when the left side does not decide. Compile it into its own hoist and
  # emit everything inside the conditional.
  if (is.null(hoist)) {
    stop("internal error: `", op, "` requires hoist context", call. = FALSE)
  }
  # The result must remain visible outside the nested right-operand block.
  # Declare it in the procedure scope so block-local temporaries cannot
  # shadow it.
  tmp <- scope_unique_var(scope, mode = "logical", dims = NULL)
  register_openmp_private(scope, tmp@name)
  # Lowering errors anywhere in the right operand become diagnostics
  # inside this branch. The emitted prefix still runs before the error.
  sub <- new_hoist(scope, defer_errors = TRUE)
  right <- tryCatch(
    r2f(
      args[[2L]],
      scope,
      ...,
      hoist = sub,
      defer_andor_error = TRUE
    ),
    error = identity
  )
  if (inherits(right, "error")) {
    emit_quickr_error_if(".true.", conditionMessage(right), sub, scope)
    right <- Fortran(".false.", Variable("logical"))
  } else {
    right <- check_short_circuit_operand(
      right,
      op,
      sub,
      scope,
      defer_error = TRUE
    )
  }

  hoist$emit(glue("{tmp@name} = {left}"))
  cond <- if (op == "&&") tmp@name else glue(".not. {tmp@name}")
  hoist$emit(glue("if ({cond}) then"))
  hoist$emit(indent(sub$render(glue("{tmp@name} = {right}"))))
  hoist$emit("end if")
  Fortran(tmp@name, tmp)
}

register_r2f_handler(c("&&", "||"), lower_short_circuit_operator)
