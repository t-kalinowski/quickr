skip_on_cran()

test_that("drop = FALSE keeps omitted axes when slicing a matrix", {
  fn <- function(x, lo, hi) {
    declare(
      type(x = double(NA, NA)),
      type(lo = integer(1)),
      type(hi = integer(1))
    )
    x[lo:hi, , drop = FALSE]
  }

  x <- matrix(as.double(1:6), 3, 2)
  expect_translation_snapshots(fn)
  expect_quick_identical(
    fn,
    list(x, 3L, 2L),
    list(x, 1L, 1L),
    list(matrix(double(), 3, 0), 1L, 2L)
  )
})

test_that("drop = FALSE keeps a row selected by a scalar argument", {
  fn <- function(x, i) {
    declare(type(x = double(NA, NA)), type(i = integer(1)))
    x[i, , drop = FALSE]
  }

  expect_quick_identical(fn, list(matrix(as.double(1:6), 3, 2), 2L))
  expect_translation_snapshots(fn)
})

test_that("drop = FALSE leaves vector indexing unchanged", {
  fn <- function(x, i) {
    declare(type(x = integer(NA)), type(i = integer(1)))
    x[i, drop = FALSE]
  }

  expect_quick_identical(fn, list(1:3, 2L))

  whole <- function(x) {
    declare(type(x = integer(1)))
    x[, drop = FALSE]
  }
  expect_quick_identical(whole, 1L)
})

test_that("drop = TRUE drops only omitted axes known to be singletons", {
  fn <- function(x) {
    declare(type(x = double(NA, 1)))
    x[,, drop = TRUE]
  }

  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(matrix(as.double(1:3), 3, 1)))
})

test_that("subscript drop=TRUE drops length-1 ranges like 1:1", {
  fn <- function(x) {
    declare(type(x = double(1, 1, 2, 3, 4)))
    x[1:1, 1:1, 1:2, 1:3, 1:4]
  }

  x <- array(as.double(1:24), dim = c(1, 1, 2, 3, 4))
  expect_quick_identical(fn, list(x))
})

test_that("separate calls in a range can select more than one row", {
  fn <- function(x) {
    declare(type(x = double(NA, NA)))
    calls <- 0L
    row_index <- function() {
      calls <<- calls + 1L
      calls
    }
    rows <- x[row_index():row_index(), ]
    sum(rows) + calls
  }

  expect_quick_identical(fn, list(matrix(as.double(1:6), 3, 2)))
  expect_translation_snapshots(fn)
})

test_that("subset assignment preserves length-1 range rank on the LHS", {
  fn <- function() {
    declare({
      type(out = double(2L, 4L, 3L))
      type(tmp = double(1L, 4L, 3L))
    })

    out <- array(0.0, dim = c(2L, 4L, 3L))
    tmp <- array(1.0, dim = c(1L, 4L, 3L))

    for (i in seq_len(2L)) {
      out[i:i, , ] <- tmp
    }

    out
  }

  fq <- quick(fn)
  expect_identical(fn(), fq())
})
