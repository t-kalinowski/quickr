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

test_that("a modified range bound cannot size a returned slice", {
  fn <- function(x, lo, hi) {
    declare(
      type(x = double(NA, NA)),
      type(lo = integer(1)),
      type(hi = integer(1))
    )
    lo <- lo + 1L
    x[lo:hi, , drop = FALSE]
  }

  reversed <- function(x, n) {
    declare(type(x = double(NA, NA)), type(n = integer(1)))
    n <- n - 1L
    x[rev(1L:n), , drop = FALSE]
  }

  message <- "returned array dimensions must be known from the inputs"
  expect_error(quick(fn), message)
  expect_error(quick(reversed), message)
})

test_that("a range bound can include an omitted subscript", {
  fn <- function(x, y) {
    declare(type(x = double(NA, NA)), type(y = integer(NA, NA)))
    sum(x[1L:max(y[, 1L]), ])
  }

  expect_quick_identical(fn, list(matrix(as.double(1:6), 3), matrix(1:2, 2)))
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

  deferred <- function(x) {
    declare(type(x = double(NA)), type(y = double(NA)))
    y <- x[2L, drop = FALSE]
    sum(y)
  }
  expect_quick_identical(deferred, as.double(1:3))
  expect_translation_snapshots(deferred)

  ranged <- function(x) {
    declare(type(x = double(NA)), type(y = double(NA)))
    y <- x[2L:2L, drop = FALSE]
    sum(y)
  }
  expect_quick_identical(ranged, as.double(1:3))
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

test_that("wrapped singleton ranges still drop their axes", {
  fn <- function(x) {
    declare(type(x = double(NA, NA, NA)))
    x[rev(1:1), (2:2), , drop = TRUE]
  }

  expect_quick_identical(fn, array(as.double(1:12), c(3, 2, 2)))
  expect_translation_snapshots(fn)
})

test_that("reassigned counts determine the number of selected rows", {
  fn <- function(x, change) {
    declare(type(x = double(NA, NA)), type(change = integer(1)))
    n <- 1L
    n <- n + change
    copies <- n
    c(sum(x[seq_len(n), ]), sum(x[rep.int(2L, copies), ]))
  }

  x <- matrix(as.double(1:6), 3, 2)
  expect_quick_identical(fn, list(x, 1L), list(x, -1L))
  expect_translation_snapshots(fn)
})

test_that("a loop can change the count after a slice", {
  fn <- function(x) {
    declare(type(x = double(3, 2)))
    n <- 1L
    out <- numeric(3)
    for (i in 1L:3L) {
      out[i] <- sum(x[seq_len(n), ]) + sum(x[rep.int(2L, n), ])
      n <- n + 1L
    }
    out
  }

  expect_quick_identical(fn, matrix(as.double(1:6), 3))
})

test_that("a later assignment cannot change the rank of an earlier slice", {
  fn <- function(x) {
    declare(type(x = double(3, 2)))
    n <- 1L
    row <- x[seq_len(n), ]
    n <- 2L
    row
  }
  expect_quick_identical(fn, matrix(as.double(1:6), 3))
})

test_that("a fixed count in a loop still drops the selected axis", {
  fn <- function(x) {
    declare(type(x = double(3, 2)))
    n <- 1L
    out <- numeric(2)
    for (i in 1:2) {
      out <- x[seq_len(n), ] + out
    }
    out
  }

  expect_quick_identical(fn, matrix(as.double(1:6), 3))
})

test_that("a stored singleton and seq_along it both drop their axes", {
  fn <- function(x) {
    declare(type(x = double(NA, NA, NA)))
    idx <- 2:2
    x[seq_along(idx), idx, , drop = TRUE]
  }

  expect_quick_identical(fn, array(as.double(1:12), c(3, 2, 2)))
})

test_that("stored and reversed singleton sequences keep their rank on replacement", {
  fn <- function(x, row) {
    declare(type(x = double(3, 2)), type(row = double(1, 2)))
    idx <- 2L:2L
    x[idx, ] <- row
    x[rev(1:1), ] <- row
    x
  }

  expect_quick_identical(fn, list(matrix(0, 3, 2), matrix(c(4, 7), 1)))
  expect_translation_snapshots(fn)
})

test_that("separate calls in a range can select more than one row", {
  fn <- function(x, delta) {
    declare(type(x = double(NA, NA)), type(delta = integer(1)))
    calls <- 0L
    row_index <- function() {
      calls <<- calls + 1L
      2L + (calls - 1L) * delta
    }
    rows <- x[seq(row_index(), row_index(), by = 1L), ]
    sum(rows) + calls
  }

  x <- matrix(as.double(1:6), 3, 2)
  qfn <- quick(fn)
  expect_identical(qfn(x, 1L), fn(x, 1L))
  expect_error(qfn(x, -1L), "wrong sign")
  expect_translation_snapshots(fn)
})

test_that("matching arithmetic bounds select a single row", {
  fn <- function(x, k) {
    declare(type(x = double(NA, NA)), type(k = integer(1)))
    x[as.integer(k / 2L):as.integer(k / 2L), ]
  }

  expect_quick_identical(fn, list(matrix(as.double(1:6), 3, 2), 4L))
})

test_that("each random range bound consumes one draw", {
  fn <- function(x) {
    declare(type(x = double(3)))
    sum(x[as.integer(runif(1, 1, 4)):as.integer(runif(1, 1, 4))])
  }

  qfn <- quick(fn)
  withr::local_seed(123)
  x <- c(1, 2, 4)
  expected <- c(fn(x), runif(1))
  set.seed(123)
  expect_identical(c(qfn(x), runif(1)), expected)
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
