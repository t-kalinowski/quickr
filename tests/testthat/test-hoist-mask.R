# Unit test for mask hoisting

skip_on_cran()

test_that("hoist mask", {
  # no mask to hoist
  fn <- function(x) {
    declare(type(x = double(NA)))
    out <- max(x)
    out
  }

  fsub <- r2f(fn)
  cwrapper <- make_c_bridge(fsub)

  expect_snapshot(
    {
      fn
      cat(fsub)
      cat(cwrapper)
    },
    transform = scrub_environment
  )

  x <- runif(100, -10, 10)
  qfn := quick(fn)
  expect_equal(qfn(x), fn(x))

  # mask hoists
  fn <- function(x) {
    declare(type(x = double(NA)))
    out <- max(x[x >= 0])
    out
  }

  fsub <- r2f(fn)
  cwrapper <- make_c_bridge(fsub)

  expect_snapshot(
    {
      fn
      cat(fsub)
      cat(cwrapper)
    },
    transform = scrub_environment
  )

  x <- runif(100, -10, 10)
  qfn := quick(fn)
  expect_equal(qfn(x), fn(x))
  # bench::mark(qfn(x), fn(x), relative = T)
})

test_that("nested reductions each consume their own mask", {
  fn <- function(x, m) {
    declare(type(x = double(n)), type(m = logical(n)))
    out <- sum(x * as.double(any(x[m] > 1)))
    out
  }
  x <- c(0.5, 2, 3)
  expect_quick_identical(fn, list(x, c(TRUE, FALSE, TRUE)))
  expect_quick_identical(fn, list(x, c(TRUE, FALSE, FALSE)))

  fn_all <- function(x, m) {
    declare(type(x = double(n)), type(m = logical(n)))
    out <- sum(x * as.double(all(x[m] > 1)))
    out
  }
  expect_quick_identical(fn_all, list(x, c(FALSE, TRUE, TRUE)))
  expect_quick_identical(fn_all, list(x, c(TRUE, FALSE, TRUE)))
})

test_that("a reversal consumes a subset before changing the order", {
  fn <- function(x, keep) {
    declare(type(x = double(n)), type(keep = logical(n)))
    sum(rev(x[keep]))
  }
  x <- c(10, 20, 40)
  expect_translation_snapshots(fn)
  expect_quick_identical(
    fn,
    list(x, c(TRUE, TRUE, FALSE)),
    list(x, rep(FALSE, 3))
  )
})

test_that("a later operand cannot change a selection already made", {
  fn <- function(x, keep) {
    declare(type(x = double(n)), type(keep = logical(n)))
    change <- function() {
      keep[1L] <<- FALSE
      1
    }
    sum(x[keep] + change())
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(c(10, 20, 40), c(TRUE, TRUE, FALSE)))
})

test_that("equal selections can share a reduction mask", {
  fn <- function(x, keep) {
    declare(type(x = double(n)), type(keep = logical(n)))
    sum((x[keep] + x[keep]) * 2)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(c(10, 20, 40), c(TRUE, TRUE, FALSE)))
})

test_that("another vector must match the selected length", {
  fn <- function(x, keep, y) {
    declare(type(x = double(n)), type(keep = logical(n)), type(y = double(k)))
    sum(x[keep] + y)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(c(10, 20, 40), c(TRUE, TRUE, FALSE), c(1, 2)))
})

test_that("a matrix uses the selected values once per column", {
  fn <- function(x, keep, y) {
    declare(
      type(x = double(n)),
      type(keep = logical(n)),
      type(y = double(2, 2))
    )
    sum(y - x[keep])
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(
    fn,
    list(c(10, 20, 40), c(TRUE, TRUE, FALSE), matrix(c(1, 2, 3, 4), 2L))
  )
})

test_that("a temporary array can still have a pending mask read", {
  fn <- function(x, keep) {
    declare(type(x = double(n)), type(keep = logical(n)))
    data <- function() x + 1
    change <- function() {
      keep[1L] <<- FALSE
      1
    }
    sum(data()[keep] + change())
  }
  expect_quick_identical(fn, list(c(10, 20, 40), c(TRUE, TRUE, FALSE)))
})
