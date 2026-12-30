skip_on_cran()

test_that("runif generates random numbers", {
  ## test simple runif
  fn <- function(n) {
    declare(type(n = integer(1)))
    runif(n)
  }

  expect_translation_snapshots(fn)
  qrunif <- quick(fn)

  expect_identical(
    set_seed_and_call(runif, 5L),
    set_seed_and_call(qrunif, 5L)
  )

  expect_identical(
    set_seed_and_call(runif, 1L),
    set_seed_and_call(qrunif, 1L)
  )

  # scalar runif in fortran local
  fn <- function(x) {
    declare(type(x = double(NA)))
    x * runif(1)
  }
  expect_translation_snapshots(fn)
  qfn <- quick(fn)

  x <- runif(5)
  expect_identical(
    set_seed_and_call(fn, x),
    set_seed_and_call(qfn, x)
  )

  # 1d runif array in fortran local
  fn <- function(x) {
    declare(type(x = double(NA)))
    x * runif(length(x))
  }
  expect_translation_snapshots(fn)
  qfn <- quick(fn)

  expect_identical(
    set_seed_and_call(fn, x),
    set_seed_and_call(qfn, x)
  )
})

test_that("runif with min/max", {
  fn <- function(n, a, b) {
    declare(
      type(n = integer(1)),
      type(a = double(1)),
      type(b = double(1))
    )
    runif(n, a, b)
  }

  expect_translation_snapshots(fn)
  qfn <- quick(fn)

  expect_identical(
    set_seed_and_call(fn, 10L, 3, 11),
    set_seed_and_call(qfn, 10L, 3, 11)
  )

  expect_identical(
    set_seed_and_call(fn, 1L, 3, 11),
    set_seed_and_call(qfn, 1L, 3, 11)
  )

  fn <- function(n, b) {
    declare(
      type(n = integer(1)),
      type(b = double(1))
    )
    runif(n, max = b)
  }

  expect_translation_snapshots(fn)
  qfn <- quick(fn)

  expect_identical(
    set_seed_and_call(fn, 10L, 20),
    set_seed_and_call(qfn, 10L, 20)
  )

  fn <- function(b) {
    declare(
      type(b = double(1))
    )
    runif(1, max = b)
  }

  expect_translation_snapshots(fn)
  qfn <- quick(fn)

  expect_identical(
    set_seed_and_call(fn, 20),
    set_seed_and_call(qfn, 20)
  )

  fn <- function(b) {
    declare(
      type(b = double(1))
    )
    runif(10, max = b)
  }

  expect_translation_snapshots(fn)
  qfn <- quick(fn)

  expect_identical(
    set_seed_and_call(fn, 20),
    set_seed_and_call(qfn, 20)
  )
})

test_that("impure runif() bounds are evaluated exactly once", {
  # `min` is spliced twice into the emitted expression, and the implied-do
  # for array results would re-evaluate spliced bounds per element; R
  # evaluates bounds once per call.
  fn <- function() {
    out <- runif(2L, runif(1L), 10)
    out
  }
  expect_translation_snapshots(fn)
  qfn <- quick(fn)

  expect_identical(
    set_seed_and_call(fn),
    set_seed_and_call(qfn)
  )

  set.seed(1)
  qfn()
  q_next <- runif(1L)
  set.seed(1)
  fn()
  r_next <- runif(1L)
  expect_identical(q_next, r_next)
})

test_that("runif reads the count and lower bound before a call changes them", {
  fn <- function(n, x) {
    declare(type(n = integer(1)), type(x = double(1)))
    change <- function() {
      n <<- n - 1L
      x <<- x + 1
      7
    }
    runif(n, x, change())
  }
  qfn <- quick(fn)
  expected <- set_seed_and_call(fn, 3L, 2)
  after <- .Random.seed
  expect_identical(set_seed_and_call(qfn, 3L, 2), expected)
  expect_identical(.Random.seed, after)
  expect_translation_snapshots(fn)
})

test_that("shape inquiries evaluate inline random draws", {
  fn <- function(n, take) {
    declare(type(n = integer(1)), type(take = logical(1)))
    fixed <- length(runif(3L))
    dynamic <- length(runif(n))
    total <- 0L
    if (take) {
      for (i in seq_along(runif(2L))) {
        total <- total + i
      }
    }
    next_draw <- runif(1L)
    list(fixed, dynamic, total, next_draw)
  }
  expect_translation_snapshots(fn)
  qfn <- quick(fn)
  for (take in c(FALSE, TRUE)) {
    expected <- set_seed_and_call(fn, 3L, take)
    seed <- .Random.seed
    expect_identical(set_seed_and_call(qfn, 3L, take), expected)
    expect_identical(.Random.seed, seed)
  }
})
