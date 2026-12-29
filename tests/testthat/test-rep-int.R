skip_on_cran()

test_that("rep.int works in subset indexing", {
  f <- function(x) {
    declare(type(x = double(10)))
    x[rep.int(1L, 5L)]
  }

  expect_quick_identical(f, list(as.double(1:10)))
})

test_that("rep.int with one index preserves a matrix row", {
  fn <- function(x, i) {
    declare(type(x = double(NA, NA)), type(i = integer(1)))
    x[rep.int(i, 1L), 1:2, drop = FALSE]
  }

  expect_quick_identical(fn, list(matrix(as.double(1:6), 3, 2), 2L))
})

test_that("a singleton section can replace a matrix element by linear index", {
  fn <- function(x, i) {
    declare(type(x = double(3, 2)), type(i = integer(1)))
    x[rep.int(i, 1L)] <- 9
    x[2L:2L] <- 8
    x
  }

  expect_quick_identical(fn, list(matrix(as.double(1:6), 3), 5L))
  expect_translation_snapshots(fn)
})

test_that("rep.int reads the index before evaluating the count", {
  fn <- function(x, i) {
    declare(type(x = double(n)), type(i = integer(1)))
    change <- function() {
      i <<- 2L
      2L
    }
    sum(x[rep.int(i, change())])
  }
  expect_quick_identical(fn, list(c(3, 4, 5), 1L))
  expect_translation_snapshots(fn)
})

test_that("a singleton index keeps its row when a later index changes it", {
  fn <- function(x, i) {
    declare(type(x = double(3, 2)), type(i = integer(1)))
    bump <- function() {
      i <<- 2L
      1L
    }
    sum(x[rep.int(i, 1L), bump(), drop = FALSE])
  }
  expect_quick_identical(fn, list(matrix(as.double(1:6), 3), 1L))
  expect_translation_snapshots(fn)
})

test_that("grouping preserves index syntax on reads and replacements", {
  fn <- function(x) {
    declare(type(x = double(4)))
    x[(1L:2L)] <- x[(rep.int(3L, 2L))]
    x
  }
  expect_quick_identical(fn, c(1, 2, 3, 4))
  expect_translation_snapshots(fn)
})

test_that("rep.int is not silently supported outside subset indexing", {
  # Regression: a rep.int() handler intended for subscripts must not change
  # program semantics when called as a general value constructor.
  f <- function(n) {
    declare(type(n = integer(1)))
    rep.int(1.5, n)
  }

  expect_error(quick(f), "rep.int", fixed = TRUE)
})

test_that("rep.int fails cleanly (no internal slot errors) for NULL args in indexing", {
  bad_x <- function(x) {
    declare(type(x = double(10)))
    x[rep.int(NULL, 2L)]
  }
  bad_times <- function(x) {
    declare(type(x = double(10)))
    x[rep.int(1L, NULL)]
  }

  # Prior bug: would error with "no applicable method for '@' applied to an
  # object of class \"NULL\"" rather than a controlled message.
  expect_error(quick(bad_x), "rep.int\\(\\)", fixed = FALSE)
  expect_error(quick(bad_times), "rep.int\\(\\)", fixed = FALSE)
})

test_that("rep.int supports named times= in subset indexing", {
  f <- function(x) {
    declare(type(x = double(10)))
    x[rep.int(3L, times = 2L)]
  }

  expect_quick_identical(f, list(as.double(1:10)))
})

test_that("rep.int supports non-literal times in subset indexing", {
  f <- function(x, n) {
    declare(type(x = double(10)))
    declare(type(n = integer(1)))
    x[rep.int(2L, n)]
  }

  expect_quick_identical(f, list(as.double(1:10), 4L))
})
