skip_on_cran()

test_that("arithmetic reads a binding before a later call replaces it", {
  fn <- function(x) {
    declare(type(x = double(1)))
    change <- function() {
      x <<- 5
      1
    }
    x + change()
  }
  expect_quick_identical(fn, 2, -3)
  expect_translation_snapshots(fn)
})

test_that("a compound array operand survives a nested write", {
  fn <- function(x) {
    declare(type(x = double(n)))
    change <- function() {
      x[1L] <<- 7
      2
    }
    later <- function() change()
    (x + 1) * later() + x
  }
  expect_quick_identical(fn, c(1, 2, 3), 4)
  expect_translation_snapshots(fn)
})

test_that("an ordered read follows a forwarded argument binding", {
  fn <- function(x) {
    declare(type(x = double(1)))
    change <- function() {
      x <<- 5
      1
    }
    add <- function(value) value + change()
    add(x)
  }
  expect_quick_identical(fn, 2)
})

test_that("logical and repeated operands keep their values at each read", {
  fn <- function(x) {
    declare(type(x = logical(1)))
    change <- function() {
      x <<- !x
      TRUE
    }
    c(x, change(), x, change(), x)
  }
  expect_quick_identical(fn, TRUE, FALSE)
})

test_that("a transposed operand is read before the other matrix is computed", {
  fn <- function(x) {
    declare(type(x = double(2, 2)))
    change <- function() {
      x[1L, 1L] <<- 9
      x
    }
    t(x) %*% change()
  }
  expect_quick_identical(fn, matrix(c(1, 2, 3, 4), 2))
  expect_translation_snapshots(fn)
})

test_that("a stored operand and an unrelated array stay in place", {
  fn <- function(x, y) {
    declare(type(x = double(n)), type(y = double(n)))
    twice <- function(v) v * 2
    change <- function() {
      x[1L] <<- 9
      1
    }
    twice(x) + y + change()
  }
  expect_quick_identical(fn, list(c(4, 3), c(2, 1)))
  expect_translation_snapshots(fn)
})

test_that("numeric reductions preserve named arguments before later calls", {
  fn <- function(x) {
    declare(type(x = double(1)))
    change <- function() {
      x <<- x + 1
      3
    }
    c(
      sum(x, change()),
      prod(x, change()),
      min(x, change()),
      max(x, change()),
      sum(x, 1) + change()
    )
  }
  expect_quick_identical(fn, -1, 6)
  expect_translation_snapshots(fn)
})

test_that("logical reductions read their arguments before later writes", {
  fn <- function(x) {
    declare(type(x = logical(1)))
    change <- function() {
      x <<- !x
      FALSE
    }
    c(any(x, change()), all(x, !change()))
  }
  expect_quick_identical(fn, TRUE, FALSE)
  expect_translation_snapshots(fn)
})

test_that("matrix calls read their first input before a later write", {
  fn <- function(x) {
    declare(type(x = double(2, 2)))
    change <- function() {
      x[1L, 1L] <<- x[1L, 1L] + 1
      x
    }
    cbind(crossprod(x, change()), tcrossprod(x, change()))
  }
  expect_quick_identical(fn, diag(c(2, 4)))
  expect_translation_snapshots(fn)
})

test_that("solves preserve the coefficient matrix while computing the right hand side", {
  fn <- function(x) {
    declare(type(x = double(2, 2)))
    change <- function() {
      x[1L, 1L] <<- x[1L, 1L] + 1
      x
    }
    cbind(
      solve(x, change()),
      qr.solve(x, change()),
      forwardsolve(x, change()),
      backsolve(x, change())
    )
  }
  expect_quick_equal(fn, diag(c(2, 4)))
  expect_translation_snapshots(fn)
})

test_that("outer products preserve an input across a call", {
  fn <- function(x) {
    declare(type(x = double(2)))
    change <- function() {
      x[1L] <<- x[1L] + 1
      x
    }
    cbind(outer(x, change()), x %o% change())
  }
  expect_quick_identical(fn, c(2, 4))
  expect_translation_snapshots(fn)
})

test_that("qr.solve forces the tolerance between the matrix and right hand side", {
  fn <- function(x) {
    declare(type(x = double(2, 2)))
    change <- function() {
      x[1L, 1L] <<- 8
      1e-7
    }
    qr.solve(x, x, tol = change())
  }
  expect_quick_equal(fn, diag(c(2, 4)))
  expect_translation_snapshots(fn)
})

test_that("a subscript reads the array before computing the index or mask", {
  fn <- function(x) {
    declare(type(x = double(n)))
    first <- function() {
      x[1L] <<- 5
      1L
    }
    positive <- function() {
      x[1L] <<- 8
      x > 0
    }
    c(x[first()], sum(x[positive()]))
  }
  expect_quick_identical(fn, c(2, -1, 3))
  expect_translation_snapshots(fn)
})

test_that("a later index cannot change an earlier index or range", {
  fn <- function(x, i) {
    declare(type(x = double(3, 2)), type(i = integer(1)))
    next_row <- function() {
      i <<- i + 1L
      1L
    }
    c(x[i, next_row()], sum(x[i:3L, next_row()]))
  }
  expect_quick_identical(fn, list(matrix(as.double(1:6), 3), 1L))
  expect_translation_snapshots(fn)
})

test_that("range endpoints are evaluated once and in order", {
  fn <- function(x, i) {
    declare(type(x = double(3, 2)), type(i = integer(1)))
    last <- function() {
      i <<- 2L
      3L
    }
    sum(x[i:last(), 1L])
  }
  expect_quick_identical(fn, list(matrix(as.double(1:6), 3), 1L))
  expect_translation_snapshots(fn)
})

test_that("dropping a singleton range keeps the index read before a later call", {
  fn <- function(x, i) {
    declare(type(x = double(3, 2)), type(i = integer(1)))
    change <- function() {
      i <<- 2L
      1L
    }
    x[i:i, change()]
  }
  expect_quick_identical(fn, list(matrix(as.double(1:6), 3), 1L))
  expect_translation_snapshots(fn)
})

test_that("replacement uses the original array and earlier indices", {
  fn <- function(x, i) {
    declare(type(x = double(2, 2)), type(i = integer(1)))
    change <- function() {
      i <<- 2L
      x[1L, 1L] <<- 8
      2L
    }
    x[i, change()] <- 7
    x
  }
  expect_quick_identical(fn, list(diag(c(2, 4)), 1L))
  expect_translation_snapshots(fn)
})
