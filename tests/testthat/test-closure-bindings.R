skip_on_cran()

test_that("a loop carries the last closure call result into the next iteration", {
  fn <- function(x, n) {
    declare(type(x = double(1)), type(n = integer(1)))
    inc <- function(n) n + 1
    wrap <- function(v) {
      for (i in seq_len(n)) {
        v <- inc(v)
      }
      v
    }
    wrap(x)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(10, 0L), list(10, 1L), list(10, 3L))
})

test_that("callbacks and replacements update a local copy across iterations", {
  fn <- function(x) {
    declare(type(x = double(n)))
    map <- function(v) {
      for (i in seq_len(3L)) {
        v <- sapply(v, function(a) a + 1)
      }
      v
    }
    edit <- function(v) {
      for (i in seq_along(v)) {
        v[i] <- v[i] + 1
      }
      v
    }
    y <- map(x)
    z <- edit(x)
    list(x, y, z)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, c(10, 20, 40))
})

test_that("while and repeat see the most recent value of a formal", {
  fn <- function(x) {
    declare(type(x = double(1)))
    f <- function(v) {
      i <- 0L
      while (v < 12 && i < 3L) {
        v <- v + 1
        i <- i + 1L
      }
      v
    }
    g <- function(v) {
      i <- 0L
      repeat {
        v <- v + 1
        i <- i + 1L
        if (i == 3L) break
      }
      v
    }
    c(f(x), g(x))
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, 10, 15)
})

test_that("both arms start with the incoming closure argument", {
  fn <- function(x, flag) {
    declare(type(x = double(1)), type(flag = logical(1)))
    inc <- function(n) n + 1
    wrap <- function(v) {
      if (flag) {
        v <- inc(v)
      } else {
        v <- v + 2
      }
      v
    }
    wrap(x)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(10, TRUE), list(10, FALSE))
})

test_that("a first overwrite can introduce a differently shaped local", {
  fn <- function(x) {
    declare(type(x = double(3)))
    wrap <- function(v) {
      total <- 0
      for (i in seq_along(x)) {
        v <- x[i]
        total <- total + v
      }
      total
    }
    wrap(x)
  }
  expect_quick_identical(fn, c(10, 20, 40))
})

test_that("a loop can edit its own copy of a captured array", {
  fn <- function(x) {
    declare(type(x = double(n)))
    edit <- function() {
      {
        x[1L] <<- 9
        for (i in seq_along(x)) {
          x[i] <- x[i] + 1
        }
      }
      x
    }
    y <- edit()
    list(x, y)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, 10, c(10, 20, 40))
})

test_that("an unconditional loop overwrite can change a capture's shape", {
  fn <- function(x) {
    declare(type(x = double(3)))
    overwrite <- function() {
      for (i in seq_len(1L)) {
        x <- 1
      }
      x
    }
    overwrite()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, c(10, 20, 40))
})

test_that("a fixed array supplies at least one iteration before a read", {
  fn <- function(x) {
    declare(type(x = double(3)))
    last_value <- function() {
      for (item in x) {
        x <- item
      }
      x
    }
    last_index <- function(v) {
      for (i in seq_along(v)) {
        v <- i
      }
      v
    }
    value <- last_value()
    index <- last_index(x)
    list(value, index)
  }
  expect_quick_identical(fn, c(10, 20, 40))
})

test_that("a skipped write leaves the captured value available", {
  fn <- function(x, indices) {
    declare(type(x = double(1)), type(indices = integer(n)))
    overwrite <- function() {
      seq_len <- function(n) indices
      for (i in seq_len(1L)) {
        x <- 1
      }
      x
    }
    early <- function() {
      for (i in 2L:1L) {
        if (length(indices) == 0L) {
          break
        }
        x <- 42
      }
      x
    }
    first <- overwrite()
    second <- early()
    list(first, second)
  }
  expect_quick_identical(fn, list(10, integer()), list(10, 1L))
})

test_that("initializing a capture keeps the parallel directive on its loop", {
  fn <- function(x, total) {
    declare(type(x = double(n)), type(total = double(1)))
    add <- function() {
      declare(parallel())
      for (i in seq_along(x)) {
        total <- total + x[i]
      }
      total
    }
    add()
  }
  expect_error(quick(fn), "shared scalar accumulator `total`", fixed = TRUE)
})
