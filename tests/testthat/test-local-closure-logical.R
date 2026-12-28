skip_on_cran()

test_that("zero-argument local closures can return logical constants", {
  fn <- function(x) {
    declare(type(x = integer(1)))
    yes <- function() TRUE
    no <- function() FALSE
    positive <- yes()
    negative <- no()
    c(positive, negative, x > 0L)
  }

  expect_quick_identical(fn, -1L, 0L, 1L)
  expect_translation_snapshots(fn)
})

test_that("logical-only closures work in selected and skipped lazy branches", {
  fn <- function(flag) {
    declare(type(flag = logical(1)))
    yes <- function() TRUE
    no <- function() FALSE
    c(flag && yes(), flag && no(), flag || yes(), flag || no())
  }

  expect_quick_identical(fn, FALSE, TRUE)
  expect_translation_snapshots(fn)
})

test_that("inferring a logical callback emits each nested procedure once", {
  fn <- function(x) {
    declare(type(x = double(NA)))
    positive <- function(z) (function(value) value > 0)(z)
    out <- sapply(x, positive)
    out
  }

  expect_quick_identical(fn, c(-1, 0, 1))
  expect_translation_snapshots(fn)
})

test_that("calls share a predicate across local and returned logical values", {
  fn <- function(x, y) {
    declare(type(x = double(1)), type(y = double(NA)))
    positive <- function(value) value > 0
    closure1. <- positive(x)
    opposite <- !closure1.
    flags <- sapply(y, positive)
    next_flag <- positive(x + 1)
    list(opposite = opposite, flags = flags, next_flag = next_flag)
  }

  expect_quick_identical(fn, list(-0.5, c(-1, 0, 1)), list(2, c(2, -2)))
  expect_translation_snapshots(fn)
})

test_that("a predicate used as an expression retains its logical result", {
  fn <- function(x) {
    declare(type(x = double(1)))
    positive <- function(value) value > 0
    out <- positive(x)
    other <- !positive(x + 1)
    list(out = out, other = other)
  }

  expect_quick_identical(fn, -2, -0.5, 1)
})

test_that("anonymous procedures do not hide a user binding", {
  fn <- function(x) {
    declare(type(x = double(1)))
    closure1. <- x + 1
    (function(value) value > 0)(closure1.)
  }

  expect_quick_identical(fn, -2, -0.5)
})

test_that("logical bindings and logical expressions can share a closure", {
  fn <- function(x) {
    declare(type(x = logical(NA)))
    flip <- function(value) !value
    negated <- flip(x)
    original <- flip(!x)
    list(negated = negated, original = original)
  }

  expect_quick_identical(fn, c(TRUE, FALSE, FALSE), logical())
  expect_translation_snapshots(fn)
})

test_that("a logical input can supply an optional closure argument", {
  fn <- function(flag) {
    declare(type(flag = logical(1)))
    flip <- function(value = NULL) {
      if (is.null(value)) {
        value <- FALSE
      }
      !value
    }
    flip((flag))
  }

  expect_quick_identical(fn, TRUE, FALSE)
  expect_translation_snapshots(fn)
})
