test_that("sapply lowers scalar-return closures (named + inline)", {
  fn_named <- function(x) {
    declare(type(x = double(NA)))
    out <- double(length(x))
    f <- function(i) x[i] * 2
    out <- sapply(seq_along(out), f)
    out
  }

  fn_inline <- function(x, thresh) {
    declare(type(x = double(NA)), type(thresh = double(1)))
    out <- logical(length(x))
    out <- sapply(seq_along(out), function(i) x[i] > thresh)
    out
  }

  expect_translation_snapshots(
    fn_named,
    note = "Named local closure lowered to an internal subroutine using host association for captures (no capture arguments)."
  )
  expect_translation_snapshots(
    fn_inline,
    note = "Inline closure lowered to an internal subroutine using host association for captures (no capture arguments)."
  )

  set.seed(1)
  x <- runif(25)
  expect_quick_identical(fn_named, list(x))
  expect_quick_identical(fn_inline, list(x, 0.5))
})

test_that("sapply supports integer scalar return", {
  fn <- function(x) {
    declare(type(x = double(NA)))
    out <- integer(length(x))
    out <- sapply(seq_along(out), function(i) i * 2L)
    out
  }

  expect_translation_snapshots(
    fn,
    note = "Integer scalar return produces an integer vector."
  )

  set.seed(1)
  x <- runif(10)
  expect_quick_identical(fn, list(x))
})

test_that("sapply iterates over vector values", {
  fn <- function(x) {
    declare(type(x = double(NA)))
    out <- sapply(x, function(v) v * 2)
    out
  }

  set.seed(1)
  x <- runif(8)
  expect_quick_identical(fn, list(x))
})

test_that("sapply supports simple sequence inputs", {
  fn <- function(n) {
    declare(type(n = integer(1)))
    out <- sapply(1:n, function(v) as.double(v) + 0.5)
    out
  }

  expect_quick_identical(fn, list(5L))
})

test_that("sapply supports singleton range sizes", {
  fn <- function(n) {
    declare(type(n = integer(1)))
    out <- sapply(1:n, function(v) v + 1L)
    out
  }

  expect_quick_identical(fn, list(1L), list(4L))
})

test_that("sapply seq() validates by sign and zero step", {
  bad_sign <- function() {
    out <- sapply(seq(1L, 5L, by = -1L), function(v) v)
    out
  }

  bad_zero <- function() {
    out <- sapply(seq(1L, 2L, by = 0L), function(v) v)
    out
  }

  ok_zero <- function() {
    out <- sapply(seq(2L, 2L, by = 0L), function(v) v + 1L)
    out
  }

  expect_error(quick(bad_sign), regexp = "wrong sign in 'by' argument")
  expect_error(quick(bad_zero), regexp = "invalid '\\(to - from\\)/by'")
  expect_quick_identical(ok_zero, list())
})

test_that("sapply seq_len() validates integer scalar", {
  bad_seq_len <- function() {
    out <- sapply(seq_len(2.5), function(v) v)
    out
  }

  expect_error(
    quick(bad_seq_len),
    regexp = "seq_len\\(\\) expects an integer scalar"
  )
})

test_that("sapply supports vector return -> matrix output", {
  fn <- function(x) {
    declare(type(x = double(m, n)))
    out <- matrix(0, nrow(x), ncol(x))
    out <- sapply(seq_len(ncol(x)), function(j) x[, j] * 2.0)
    out
  }

  expect_translation_snapshots(
    fn,
    note = "Vector return from a closure simplifies to a rank-2 output."
  )

  set.seed(1)
  x <- matrix(runif(12), 3, 4)
  expect_quick_identical(fn, list(x))
})

test_that("sapply supports logical vector return -> logical matrix output", {
  fn <- function(x, thresh) {
    declare(type(x = double(m, n)), type(thresh = double(1)))
    out <- matrix(FALSE, nrow(x), ncol(x))
    out <- sapply(seq_len(ncol(x)), function(j) x[, j] > thresh)
    out
  }

  expect_translation_snapshots(
    fn,
    note = "Logical vector return simplifies to a logical matrix output."
  )

  set.seed(1)
  x <- matrix(runif(12), 3, 4)
  expect_quick_identical(fn, list(x, 0.5))
})

test_that("sapply supports matrix return -> rank-3 output", {
  fn <- function(x, k) {
    declare(type(x = double(m, n)), type(k = integer(1)))
    out <- array(0, dim = c(nrow(x), ncol(x), k))
    out <- sapply(seq_len(k), function(t) x + as.double(t), simplify = "array")
    out
  }

  expect_translation_snapshots(
    fn,
    note = "Matrix return from a closure simplifies to a rank-3 output."
  )

  set.seed(1)
  x <- matrix(runif(12), 3, 4)
  expect_quick_identical(fn, list(x, 3L))
})

test_that("sapply supports slice returns for higher-rank captures", {
  fn_rank3 <- function(x) {
    declare(type(x = double(a, b, k)))
    out <- array(0, dim = dim(x))
    out <- sapply(
      seq_len(dim(x)[3]),
      function(t) x[,, t] + 1.0,
      simplify = "array"
    )
    out
  }

  fn_rank4 <- function(x) {
    declare(type(x = double(a, b, c, k)))
    out <- array(0, dim = dim(x))
    out <- sapply(
      seq_len(dim(x)[4]),
      function(t) x[,,, t] * 2.0,
      simplify = "array"
    )
    out
  }

  expect_translation_snapshots(
    fn_rank3,
    note = "Matrix slice x[,,t] returned into a rank-3 result."
  )
  expect_translation_snapshots(
    fn_rank4,
    note = "Rank-3 slice x[,,,t] returned into a rank-4 result."
  )

  set.seed(1)
  x3 <- array(runif(24), dim = c(2, 3, 4))
  x4 <- array(runif(48), dim = c(2, 3, 2, 4))
  expect_quick_identical(fn_rank3, list(x3))
  expect_quick_identical(fn_rank4, list(x4))
})

test_that("sapply supports rank-3 return -> rank-4 output", {
  fn <- function(x, k) {
    declare(type(x = double(a, b, c)), type(k = integer(1)))
    out <- array(0, dim = c(dim(x), k))
    out <- sapply(seq_len(k), function(t) x + as.double(t), simplify = "array")
    out
  }

  expect_translation_snapshots(
    fn,
    note = "Rank-3 return from a closure simplifies to a rank-4 output."
  )

  set.seed(1)
  x <- array(runif(24), dim = c(2, 3, 4))
  expect_quick_identical(fn, list(x, 2L))
})

test_that("closures can capture and index rank>1 arrays with x[i] linear indexing", {
  fn <- function(x) {
    declare(type(x = double(3, 4)))
    out <- double(length(x))
    out <- sapply(seq_along(out), function(i) x[i] + 1.0)
    out
  }

  expect_translation_snapshots(
    fn,
    note = "Linear indexing x[i] on a rank-2 capture uses computed subscripts."
  )

  set.seed(1)
  x <- matrix(runif(12), 3, 4)
  expect_quick_identical(fn, list(x))
})

test_that("sapply can write into an existing argument variable", {
  fn <- function(out, x) {
    declare(type(out = double(n)), type(x = double(n)))
    out <- sapply(seq_along(out), function(i) x[i] + 1.0)
    out
  }

  set.seed(1)
  x <- runif(10)
  out <- rep(0, length(x))
  expect_quick_identical(fn, list(out, x))
})

test_that("sapply preserves R semantics when output is also captured", {
  fn <- function(x) {
    declare(type(x = double(m, n)))
    out <- matrix(0, nrow(x), ncol(x))
    out <- x
    out <- sapply(seq_len(ncol(out)), function(j) out[, j] + 1.0)
    out
  }

  expect_translation_snapshots(
    fn,
    note = "When the output is captured by the closure, quickr uses a hidden temp to avoid in-place updates during the loop."
  )

  set.seed(1)
  x <- matrix(runif(12), 3, 4)
  expect_quick_identical(fn, list(x))
})

test_that("closures may assign to captured variables (shadowing the host)", {
  fn <- function(x) {
    declare(type(x = double(NA)))
    out <- double(length(x))
    f <- function(i) {
      x[i] <- x[i] + 1.0
      x[i]
    }
    out <- sapply(seq_along(out), f)
    out
  }

  x1 <- c(1, 2, 3)
  x2 <- c(-1.5, 0.25, 2.0)

  expect_identical(fn(x1), x1 + 1.0)
  expect_identical(fn(x2), x2 + 1.0)
  expect_quick_identical(fn, x1, x2, as.double(seq(-10, 10)))

  qfn <- quick(fn)
  for (x0 in list(x1, x2)) {
    x <- x0
    out <- qfn(x)
    expect_identical(out, x0 + 1.0)
    expect_identical(out, fn(x0))
    expect_identical(x, x0)
  }
})

test_that("shadowed captures are reinitialized for each sapply() iteration", {
  fn <- function(x) {
    declare(type(x = double(NA)))
    out <- double(length(x))
    out <- sapply(seq_along(out), function(i) {
      x <- x + as.double(i)
      sum(x)
    })
    out
  }

  set.seed(1)
  x <- runif(6)
  expect_quick_identical(fn, list(x))
})

test_that("local closures can be called directly with multiple arguments", {
  fn <- function(nx, ny, k, dt, steps) {
    declare(
      type(nx = integer(1)),
      type(ny = integer(1)),
      type(k = double(1)),
      type(dt = double(1)),
      type(steps = integer(1))
    )

    temp <- matrix(0, nx, ny)
    temp[nx / 2, ny / 2] <- 100

    apply_boundary_conditions <- function(temp) {
      temp[1, ] <- 0
      temp[nx, ] <- 0
      temp[, 1] <- 0
      temp[, ny] <- 0
      temp
    }

    update_temperature <- function(temp, k, dt) {
      temp_new <- temp
      for (i in 2:(nx - 1)) {
        for (j in 2:(ny - 1)) {
          temp_new[i, j] <- temp[i, j] + k * dt
        }
      }
      temp_new
    }

    for (step in seq_len(steps)) {
      temp <- apply_boundary_conditions(temp)
      temp <- update_temperature(temp, k, dt)
    }

    temp
  }

  set.seed(1)
  expect_quick_identical(fn, list(10L, 8L, 0.1, 0.01, 3L))
})

test_that("local closure calls reject effectful argument promises", {
  forward <- function() {
    pair <- function(first, second) {
      c(first, second)
    }
    pair(runif(1), runif(1) + 1)
  }
  reverse <- function() {
    pair <- function(first, second) {
      c(second, first)
    }
    pair(runif(1), runif(1) + 1)
  }

  message <- "local closure calls only support pure argument expressions"
  expect_error(quick(forward), message, fixed = TRUE)
  expect_error(quick(reverse), message, fixed = TRUE)
})

test_that("local closure purity respects shadowed operators", {
  fn <- function() {
    state <- 0L
    abs <- function() {
      state <<- state + 1L
      1L
    }
    ignore <- function(x) {
      0L
    }
    ignore(abs())
  }

  expect_error(
    quick(fn),
    "local closure calls only support pure argument expressions",
    fixed = TRUE
  )
})

test_that("local closure calls reject guarded argument promises", {
  for (expr in alist(a + b, sum(1, a + b), prod(a + b, 2))) {
    fn <- eval(bquote(function(a, b) {
      declare(type(a = double(n)), type(b = double(m)))
      ignore <- function(x) 1L
      ignore(.(expr))
    }))

    expect_identical(fn(c(1, 2), c(3, 4, 5)), 1L)
    expect_error(
      quick(fn),
      "local closure calls only support pure argument expressions",
      fixed = TRUE
    )
  }

  shared <- function(a, b) {
    declare(type(a = double(n)), type(b = double(n)))
    twice <- function(x) x * 2
    twice(sum(1, a + b))
  }
  expect_quick_identical(shared, list(c(1, 2), c(3, 4)))
})

test_that("local closure arguments accept safe scalar expressions", {
  fn <- function(x) {
    declare(type(x = double(1)))
    combine <- function(half, down, up, whole, magnitude) {
      c(half, down, up, whole, magnitude)
    }
    combine(x / 2, floor(x), ceiling(x), trunc(x), sqrt(abs(x)))
  }
  expect_quick_equal(fn, -3.5, 0, 4.5)

  composed <- function(x) {
    declare(type(x = integer(1)))
    add_one <- function(y) y + 1
    add_one(as.double(x) / 2 + sqrt(9))
  }
  expect_quick_identical(composed, -3L, 0L, 4L)
})

test_that("local closure arguments accept reductions and matrix dimensions", {
  fn <- function(x) {
    declare(type(x = double(NA, NA)))
    combine <- function(total, product, size, rows, cols) {
      c(total, product, as.double(size), as.double(rows), as.double(cols))
    }
    combine(sum(x), prod(x), length(x), nrow(x), ncol(x))
  }
  expect_quick_identical(
    fn,
    matrix(as.double(1:6), 2, 3),
    matrix(double(), 0, 3)
  )
})

test_that("closure arguments allow floating division by variable and zero divisors", {
  fn <- function(x, scale) {
    declare(type(x = double(1)), type(scale = double(1)))
    identity <- function(value) value
    identity(x / scale)
  }
  expect_quick_identical(
    fn,
    list(4, 2),
    list(1, 0),
    list(-1, 0),
    list(0, 0)
  )

  integer_args <- function(x, scale) {
    declare(type(x = integer(1)), type(scale = integer(1)))
    identity <- function(value) value
    identity(x / scale)
  }
  expect_quick_identical(
    integer_args,
    list(3L, 2L),
    list(1L, 0L),
    list(0L, 0L)
  )

  unused <- function(x, scale) {
    declare(type(x = double(1)), type(scale = double(1)))
    ignore <- function(value, literal) 3L
    ignore(x / scale, 1 / 0)
  }
  expect_quick_identical(unused, list(1, 0), list(0, 0))
})

test_that("unused safe closure arguments preserve results and RNG state", {
  fn <- function(x) {
    declare(type(x = double(NA)))
    ignore <- function(count, total) 3L
    ignore(length(x), sum(x))
  }
  expect_quick_identical(fn, c(1, 2, 3), double())
  qfn <- quick(fn)
  withr::local_seed(161)
  before <- .Random.seed
  expect_identical(qfn(c(1, 2)), 3L)
  expect_identical(.Random.seed, before)
})

test_that("safe wrappers do not hide argument effects or uncertain domains", {
  expressions <- alist(
    length(runif(2)),
    sum(runif(2)),
    sqrt(abs(runif(1))),
    sqrt(x),
    x / runif(1),
    sum(x[1])
  )
  for (expr in expressions) {
    fn <- eval(bquote(function(x) {
      declare(type(x = double(1)))
      ignore <- function(value) 3L
      ignore(.(expr))
    }))
    expect_identical(fn(-1), 3L)
    expect_error(
      quick(fn),
      "local closure calls only support pure argument expressions",
      fixed = TRUE
    )
  }
})

test_that("new closure argument intrinsics respect local shadowing", {
  fn <- function(x) {
    declare(type(x = double(1)))
    sum <- function(value) {
      x <<- x + 1
      value
    }
    ignore <- function(value) 3L
    ignore(sum(x))
  }
  expect_identical(fn(2), 3L)
  expect_error(
    quick(fn),
    "local closure calls only support pure argument expressions",
    fixed = TRUE
  )
})

test_that("safe actual expressions do not extend callee default evaluation", {
  for (call in alist(read(10), read(10, ))) {
    fn <- eval(bquote(function(x) {
      declare(type(x = double(1)))
      read <- function(x, value = x / 2) value
      .(call)
    }))
    expect_identical(fn(2), 5)
    expect_error(
      quick(fn),
      "local closure calls only support pure argument expressions",
      fixed = TRUE
    )
  }
})

test_that("default arguments retain captured binding identities", {
  for (default in alist(x, (x))) {
    fn <- eval(bquote(function(x) {
      declare(type(x = double(1)))
      change <- function(value) {
        x <<- 8
        value
      }
      outer <- function(y = .(default)) change(y / 2)
      outer()
    }))
    expect_identical(fn(2), 4)
    expect_error(
      quick(fn),
      "which the callee may modify before forcing the argument",
      fixed = TRUE
    )
  }

  shadowed_compound_default <- function(x) {
    declare(type(x = double(1)))
    change <- function(value) {
      x <<- 8
      value
    }
    read <- function(value = x + 1) change(value)
    outer <- function(z) {
      x <- z + 99
      read()
    }
    outer(2)
  }
  expect_identical(shadowed_compound_default(1), 9)
  expect_error(
    quick(shadowed_compound_default),
    "which the callee may modify before forcing the argument",
    fixed = TRUE
  )
})

test_that("safe defaults use their lexical bindings at the call site", {
  fn <- function(x) {
    declare(type(x = double(1)))
    read <- function(value = x + 1) value
    outer <- function(z) {
      x <- z + 99
      read()
    }
    outer(2)
  }
  expect_quick_identical(fn, 1, 10)

  result_name <- function(res) {
    declare(type(res = double(1)))
    read <- function(value = res) value
    read()
  }
  expect_quick_identical(result_name, 1, 10)

  direct_read <- function(x) {
    declare(type(x = double(1)))
    read <- function(value = x) {
      x <<- 8
      value
    }
    read()
  }
  expect_quick_identical(direct_read, 1, 10)
})

test_that("defaults reject unavailable caller bindings and callee dependencies", {
  shadowed <- function(x) {
    declare(type(x = double(1)))
    read <- function(value = x) value
    outer <- function(x) read()
    outer(2)
  }
  expect_identical(shadowed(10), 10)
  expect_error(
    quick(shadowed),
    "cannot access `x` from the calling procedure; supply it explicitly",
    fixed = TRUE
  )

  formal <- function(x) {
    declare(type(x = double(1)))
    read <- function(x, value = x) value
    read(10)
  }
  expect_identical(formal(2), 10)
  expect_error(
    quick(formal),
    "depends on callee formals; supply it explicitly",
    fixed = TRUE
  )

  local <- function(x) {
    declare(type(x = double(1)))
    read <- function(value = x) {
      x <- 8
      value
    }
    read()
  }
  expect_identical(local(2), 8)
  expect_error(
    quick(local),
    "which is assigned in the callee; supply it explicitly",
    fixed = TRUE
  )
})

test_that("closure expressions cannot read captures modified before forcing", {
  bodies <- alist(
    {
      x <<- 8
      value
    },
    {
      change <- function() {
        x <<- 8
        NULL
      }
      change()
      value
    }
  )
  for (body in bodies) {
    fn <- eval(bquote(function(x) {
      declare(type(x = double(1)))
      read <- function(value) .(body)
      read(x / 2)
    }))
    expect_identical(fn(2), 4)
    expect_error(
      quick(fn),
      "which the callee may modify before forcing the argument",
      fixed = TRUE
    )
  }

  unrelated <- function(x) {
    declare(type(x = double(1)))
    state <- 0
    read <- function(value) {
      state <<- 1
      value + state
    }
    read(x / 2)
  }
  expect_quick_identical(unrelated, 2, 4)
})

test_that("closure argument timing distinguishes shadowed bindings", {
  bodies <- alist(
    change(x + 1),
    {
      forward <- function(x) change(x + 1)
      forward(x)
    }
  )
  for (body in bodies) {
    fn <- eval(bquote(function(x) {
      declare(type(x = double(1)))
      change <- function(value) {
        x <<- 8
        value
      }
      outer <- function(x) .(body)
      value <- outer(2)
      c(value, x)
    }))
    expect_quick_identical(fn, 1, 10)
  }

  other_binding <- function(x, y) {
    declare(type(x = double(1)), type(y = double(1)))
    change <- function(value) {
      x <<- 8
      value
    }
    outer <- function(x) change(x + 1)
    value <- outer(y)
    c(value, x, y)
  }
  expect_quick_identical(other_binding, list(1, 2), list(10, 4))
})

test_that("closure argument captures use the definition scope", {
  fn <- function(x) {
    declare(type(x = double(1)))
    identity_local <- function(value) value
    read <- function() identity_local(x)
    outer <- function(x) read()
    outer(2)
  }
  expect_quick_identical(fn, 1, 10)
})

test_that("root-defined callee writes reach caller argument checks", {
  fn <- function(x) {
    declare(type(x = double(1)))
    change <- function() {
      x <<- 8
      NULL
    }
    read <- function(value) {
      change()
      value
    }
    read(x + 1)
  }
  expect_identical(fn(2), 9)
  expect_error(
    quick(fn),
    "which the callee may modify before forcing the argument",
    fixed = TRUE
  )
})

test_that("closure arguments reject enclosing procedure captures", {
  bodies <- alist(
    {
      inner <- function() change(x + 1)
      inner()
    },
    {
      local <- x
      inner <- function() change(local + 1)
      inner()
    }
  )
  for (body in bodies) {
    fn <- eval(bquote(function(x) {
      declare(type(x = double(1)))
      change <- function(value) {
        x <<- 8
        value
      }
      outer <- function(x) .(body)
      value <- outer(2)
      c(value, x)
    }))
    expect_identical(fn(1), c(3, 8))
    expect_error(
      quick(fn),
      "from an enclosing local closure; pass it as an explicit argument",
      fixed = TRUE
    )
  }

  alias_capture <- function(x) {
    declare(type(x = double(1)))
    change <- function(value) {
      x <<- 8
      value
    }
    outer <- function(x) {
      inner <- function() change(x + 1)
      inner()
    }
    value <- outer(x)
    c(value, x)
  }
  expect_identical(alias_capture(1), c(9, 8))
  expect_error(
    quick(alias_capture),
    "from an enclosing local closure; pass it as an explicit argument",
    fixed = TRUE
  )
})

test_that("read-only compound arguments still require visible bindings", {
  fn <- function(x) {
    declare(type(x = double(1)))
    identity_local <- function(value) value
    outer <- function(x) {
      inner <- function() identity_local(x / 2)
      inner()
    }
    outer(2)
  }
  expect_identical(fn(10), 1)
  expect_error(
    quick(fn),
    "from an enclosing local closure; pass it as an explicit argument",
    fixed = TRUE
  )
})

test_that("closure formal aliases retain captured argument checks", {
  bodies <- alist(
    change(x + 1),
    {
      forward <- function(x) change(x + 1)
      forward(x)
    }
  )
  for (body in bodies) {
    fn <- eval(bquote(function(x) {
      declare(type(x = double(1)))
      change <- function(value) {
        x <<- 8
        value
      }
      outer <- function(x) .(body)
      outer(x)
    }))
    expect_identical(fn(2), 9)
    expect_error(
      quick(fn),
      "which the callee may modify before forcing the argument",
      fixed = TRUE
    )
  }
})

test_that("sapply errors for insufficient arguments", {
  expect_error(
    quick(function(x) {
      declare(type(x = double(NA)))
      out <- sapply(seq_along(x))
      out
    }),
    "sapply\\(\\) requires at least 2 arguments"
  )
})

test_that("sapply errors for unsupported simplify value", {
  expect_error(
    quick(function(x) {
      declare(type(x = double(NA)))
      out <- sapply(seq_along(x), function(i) x[i], simplify = FALSE)
      out
    }),
    'Only `sapply.*simplify = "array".*is supported'
  )
})

test_that("sapply errors for unsupported FUN", {
  expect_error(
    quick(function(x) {
      declare(type(x = double(NA)))
      out <- sapply(seq_along(x), "mean")
      out
    }),
    "unsupported FUN in sapply"
  )
})

test_that("sapply errors when FUN has wrong number of arguments", {
  expect_error(
    quick(function(x) {
      declare(type(x = double(NA)))
      f <- function(i, j) x[i] + x[j]
      out <- sapply(seq_along(x), f)
      out
    }),
    "sapply\\(\\) FUN must have exactly one named argument"
  )
})

test_that("sapply errors when output is scalar", {
  expect_error(
    quick(function(x) {
      declare(type(x = double(NA)))
      out <- 0
      out <- sapply(seq_along(x), function(i) x[i])
      out
    }),
    "sapply\\(\\) output must be an array"
  )
})

test_that("sapply errors for rank>2 output without simplify='array'", {
  expect_error(
    quick(function(x) {
      declare(type(x = double(a, b, c)))
      out <- array(0, dim = c(dim(x), 2L))
      out <- sapply(1:2, function(t) x)
      out
    }),
    'sapply\\(\\) that returns arrays requires.*simplify = "array"'
  )
})

test_that("sapply errors when named FUN is not a local closure", {
  expect_error(
    quick(function(x) {
      declare(type(x = double(NA)))
      out <- sapply(seq_along(x), sum)
      out
    }),
    "unsupported FUN in sapply\\(\\)"
  )
})
