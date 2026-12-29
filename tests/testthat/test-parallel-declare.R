skip_on_cran()

test_that("a parallel array edit takes one copy outside the loop", {
  fn <- function(x, change) {
    declare(type(x = double(n)), type(change = logical(1)))
    edit <- function() {
      declare(parallel())
      for (i in seq_along(x)) {
        if (change) {
          x[i] <- x[i] + 1
        }
      }
      x[1L] <<- 8
      x
    }
    y <- edit()
    list(x, y)
  }
  expect_translation_snapshots(fn)
  skip_if_no_openmp()
  x <- as.double(1:200)
  expect_quick_identical(fn, list(x, TRUE), list(x, FALSE))
})

test_that("a parallel loop keeps private storage only after a local write", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    edit <- function() {
      x <<- c(6, 7, 8, 9)
      declare(parallel())
      for (i in seq_along(x)) {
        if (flag) x[i] <- x[i] + 1
      }
      x <<- c(10, 20)
      sum(x) + length(x)
    }
    edit()
  }
  expect_translation_snapshots(fn)
  skip_if_no_openmp()
  expect_quick_identical(fn, TRUE, FALSE)
})

test_that("parallel reads see same-iteration host writes until a local edit", {
  fn <- function(local) {
    declare(type(local = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    y <- double(3)
    edit <- function() {
      if (local) {
        x[1L] <- 4
      }
      declare(parallel())
      for (i in seq_len(3L)) {
        x[i] <<- 9
        y[i] <<- x[i]
      }
      for (j in seq_len(2L)) {
        x[1L] <- x[1L] + 1
      }
      sum(y)
    }
    edit()
  }
  expect_translation_snapshots(fn)
  skip_if_no_openmp()
  expect_quick_identical(fn, FALSE, TRUE)
})

test_that("a parallel local edit sees a preceding write to the same host", {
  fn <- function(x, flag) {
    declare(type(x = double(3)), type(flag = logical(1)))
    edit <- function() {
      declare(parallel())
      for (i in seq_len(1L)) {
        x[1L] <<- 9
        if (flag) x[1L] <- x[1L] + 1
      }
      x
    }
    edit()
  }
  expect_translation_snapshots(fn)
  skip_if_no_openmp()
  expect_quick_identical(fn, list(c(1, 2, 3), TRUE), list(c(1, 2, 3), FALSE))
})

test_that("parallel workers cannot race to copy a changing host", {
  fn <- function(x) {
    declare(type(x = double(n)))
    change <- function(i) {
      x[i] <<- 9
      NULL
    }
    edit <- function() {
      declare(parallel())
      for (i in seq_along(x)) {
        change(i)
        x[i] <- x[i] + 1
      }
      x
    }
    edit()
  }
  expect_error(quick(fn), "both the local and enclosing `x`", fixed = TRUE)
})

test_that("declare(parallel()) and declare(omp()) parallelize loops", {
  skip_if_no_openmp()

  parallel_for <- function(x, n) {
    declare(type(n = integer(1)), type(out = double(n)))
    out <- double(n)
    declare(parallel())
    declare(type(x = double(n)))
    for (i in seq_len(n)) {
      out[i] <- x[i] + 1
    }
    out
  }

  parallel_sapply <- function(x) {
    declare(type(x = double(NA)))
    out <- double(length(x))
    declare(omp())
    out <- sapply(seq_along(out), function(i) x[i] * 2)
    out
  }

  set.seed(1)
  x <- runif(5)
  expect_quick_identical(parallel_for, list(x, 5L))
  expect_quick_identical(parallel_sapply, list(x))
})

test_that("parallel sapply needs no error handling for matching slices", {
  fn <- function(x, y) {
    declare(type(x = double(6)), type(y = double(6)))
    declare(parallel())
    out <- sapply(seq_len(3L), function(i) {
      lo <- 2L * i - 1L
      hi <- 2L * i
      sum((x[lo:hi] - y[lo:hi])^2)
    })
    out
  }
  expect_translation_snapshots(fn)
  skip_if_no_openmp()
  expect_quick_identical(fn, list(as.double(1:6), c(2, 4, 3, 4, 9, 1)))
})

test_that("parallel loops support long short-circuit private clauses", {
  withr::local_envvar(c(OMP_NUM_THREADS = "2", OMP_THREAD_LIMIT = "2"))
  for (assignments in c(20L, 80L)) {
    loop_body <- as.call(c(
      list(as.name("{")),
      rep(list(quote(out[i] <- x[i] > 0 && x[i] < 2)), assignments)
    ))
    fn <- eval(bquote(function(x) {
      declare(type(x = double(NA)), type(out = logical(length(x))))
      out <- logical(length(x))
      declare(parallel())
      for (i in seq_along(x)) {
        .(loop_body)
      }
      out
    }))
    expect_quick_identical(fn, list(rep(c(-1, 0, 1, 2, 3), 200)))
  }
})

test_that("parallel quick avoids unsupported R CMD config probes", {
  skip_if_no_openmp()
  withr::local_options(quickr.fortran_compiler = "gfortran")

  probe <- quickr_r_cmd_config_probe
  names <- character()
  local_mocked_bindings(
    quickr_r_cmd_config_probe = function(name, ...) {
      names <<- c(names, name)
      probe(name, ...)
    },
    .package = "quickr"
  )

  fn <- function(x) {
    declare(
      type(x = double(NA)),
      type(out = double(length(x)))
    )
    out <- double(length(x))
    declare(parallel())
    for (i in seq_along(x)) {
      out[i] <- x[i] + 1
    }
    out
  }

  expect_quick_identical(fn, list(c(1, 2, 3)))
  unsupported <- c("SHLIB_OPENMP_FFLAGS", "SHLIB_OPENMP_CFLAGS")
  expect_length(intersect(names, unsupported), 0L)
})

test_that("parallel sapply supports axpy patterns", {
  skip_if_no_openmp()

  axpy <- function(x, y, a) {
    declare(
      type(x = double(n)),
      type(y = double(n)),
      type(a = double(1)),
      type(out = double(n))
    )
    n <- length(x)
    out <- double(n)
    declare(parallel())
    out <- sapply(seq_along(out), function(i) a * x[i] + y[i])
    out
  }

  axpy_no_out <- function(x, y, a) {
    declare({
      type(x = double(n))
      type(y = double(n))
      type(a = double(1))
      type(out = double(n))
    })
    declare(parallel())
    sapply(seq_along(out), function(i) a * x[i] + y[i])
  }

  set.seed(123)
  x <- runif(8)
  y <- runif(8)
  a <- 0.25

  expect_quick_identical(axpy, list(x, y, a))

  qaxpy_no_out := quick(axpy_no_out)
  expect_identical(qaxpy_no_out(x, y, a), a * x + y)
})

test_that("parallel sapply supports seq_len(nrow(x))", {
  skip_if_no_openmp()

  row_sums <- function(x) {
    declare(type(x = double(NA, NA)))
    declare(parallel())
    sapply(seq_len(nrow(x)), function(r) sum(x[r, ]))
  }

  set.seed(42)
  x <- matrix(runif(12), nrow = 3)
  expect_quick_identical(row_sums, list(x))
})

test_that("parallel for-loops support value iteration", {
  skip_if_no_openmp()

  value_iter <- function(x) {
    declare(
      type(x = double(NA)),
      type(idx = integer(length(x))),
      type(out = double(length(x)))
    )
    idx <- seq_along(x)
    out <- double(length(x))
    declare(parallel())
    for (i in idx) {
      out[i] <- x[i] * 2
    }
    out
  }

  set.seed(11)
  x <- runif(6)
  expect_quick_identical(value_iter, list(x))
})

test_that("serial loop variables stay private inside parallel loops", {
  skip_if_no_openmp()

  nested_serial <- function(x) {
    declare(type(x = integer(NA)))
    out <- integer(length(x))
    declare(parallel())
    for (i in seq_along(x)) {
      for (j in 1L:3L) {
        out[i] <- out[i] + j
      }
      out[i] <- out[i] + j
    }
    out
  }

  expect_translation_snapshots(nested_serial)
  expect_quick_identical(nested_serial, integer(), integer(1000L))
})

test_that("closures cannot modify a private serial loop variable", {
  skip_if_no_openmp()

  captured_write <- function(n) {
    declare(type(n = integer(1)))
    j <- 0L
    bump <- function() {
      j <<- j + 10L
      NULL
    }
    out <- integer(n)
    declare(parallel())
    for (i in seq_len(n)) {
      for (j in 1L:3L) {
        bump()
        out[i] <- out[i] + j
      }
      out[i] <- out[i] + j
    }
    out
  }

  expect_error(
    quick(captured_write),
    "local closures cannot modify a private for-loop variable: j",
    fixed = TRUE
  )

  prior_write <- function(n) {
    declare(type(n = integer(1)))
    j <- 0L
    bump <- function() {
      j <<- j + 10L
      NULL
    }
    bump()
    out <- integer(n)
    declare(parallel())
    for (i in seq_len(n)) {
      for (j in 1L:3L) {
        out[i] <- out[i] + j
      }
      out[i] <- out[i] + j
    }
    out
  }
  expect_quick_identical(prior_write, 1L, 1000L)
})

test_that("parallel declarations require supported targets", {
  skip_if_no_openmp()

  wrong_target <- function(x) {
    declare(type(x = double(1)))
    declare(parallel())
    x <- x + 1
    x
  }

  dangling_parallel <- function(x) {
    declare(type(x = double(1)))
    declare(parallel())
    x
  }

  duplicate <- function(x) {
    declare(type(x = double(1)))
    declare(parallel())
    declare({
      omp()
    })
    x
  }

  expect_error(quick(duplicate), "declaration already pending")
  expect_error(
    quick(wrong_target),
    regexp = "parallel\\(\\)/omp\\(\\) must be followed by a for-loop or sapply\\(\\)"
  )
  expect_error(
    quick(dangling_parallel),
    regexp = "parallel\\(\\)/omp\\(\\) must be followed by a for-loop or sapply\\(\\)"
  )
})

test_that("parallel declarations do not cross control flow boundaries", {
  skip_if_no_openmp()

  if_decl <- function(x) {
    declare(type(x = double(1)))
    if (x > 0) {
      declare(parallel())
    }
    for (i in seq_len(1L)) {
      x <- x + i
    }
    x
  }

  for_body_decl <- function(x) {
    declare(type(x = double(1)))
    for (i in seq_len(1L)) {
      declare(parallel())
    }
    for (j in seq_len(1L)) {
      x <- x + j
    }
    x
  }

  expect_error(
    quick(if_decl),
    regexp = "parallel\\(\\)/omp\\(\\) must be followed by a for-loop or sapply\\(\\)"
  )
  expect_error(
    quick(for_body_decl),
    regexp = "parallel\\(\\)/omp\\(\\) must be followed by a for-loop or sapply\\(\\)"
  )
})

test_that("openmp functions that use BLAS load and run", {
  skip_if_no_openmp()

  blas_parallel <- function(x, n) {
    declare(
      type(x = double(n, n)),
      type(n = integer(1)),
      type(out = double(n, n))
    )
    declare(parallel())
    for (i in seq_len(1L)) {
      out <- x %*% x
    }
    out
  }

  set.seed(123)
  x <- matrix(runif(16), nrow = 4)
  expect_quick_equal(blas_parallel, list(x, 4L))
})
