skip_on_cran()

test_that("assigning a call result shadows the closure formal it reads", {
  fn <- function(x) {
    declare(type(x = double(1)))
    inc <- function(n) n + 1
    wrap <- function(v) {
      v <- inc(v)
      v
    }
    wrap(x)
  }
  expect_quick_identical(fn, 2, -1)
  expect_translation_snapshots(fn)
})

test_that("sapply can bind a local result over a closure formal", {
  fn <- function(x) {
    declare(type(x = double(3)))
    wrap <- function(values) {
      values <- sapply(values, function(v) v + 1)
      values
    }
    wrap(x)
  }
  expect_quick_identical(fn, c(2, 4, 6))
  expect_translation_snapshots(fn)
})

test_that("a call can read its destination through a capture", {
  fn <- function(x) {
    declare(type(x = double(n)))
    backwards <- function() rev(x)
    x <- backwards()
    x
  }
  expect_quick_identical(fn, c(10, 20, 30, 40, 50))
  expect_translation_snapshots(fn)
})

test_that("a captured result uses the stored length after its size is rebound", {
  fn <- function(n, x) {
    declare(type(n = integer(1)), type(x = double(n)))
    n <- n + 1L
    step <- function() x + 1
    x <- step()
    x
  }
  expect_quick_identical(fn, list(3L, c(1, 4, 9)))
  expect_translation_snapshots(fn)
})

test_that("local closures support if/else control flow in sapply()", {
  fn <- function(x, thresh) {
    declare(type(x = double(NA)), type(thresh = double(1)))
    out <- double(length(x))
    f <- function(i) {
      val <- 0.0
      if (x[i] > thresh) {
        val <- x[i] * 2.0
      } else {
        val <- x[i] + 1.0
      }
      val
    }
    out <- sapply(seq_along(out), f)
    out
  }

  x0 <- c(0.2, 0.4)
  expect_identical(fn(x0, 0.3), c(1.2, 0.8))
  expect_identical(fn(x0, 0.5), c(1.2, 1.4))

  set.seed(1)
  x <- runif(20)
  expect_quick_identical(
    fn,
    list(x0, 0.3),
    list(x0, 0.5),
    list(x, 0.5)
  )
})

test_that("local closures support repeat/break/next control flow in sapply()", {
  fn <- function(x, thresh, limit) {
    declare(
      type(x = double(NA)),
      type(thresh = double(1)),
      type(limit = double(1))
    )
    out <- double(length(x))
    f <- function(i) {
      acc <- 0.0
      j <- 0L
      repeat {
        j <- j + 1L
        if (j > i) {
          break
        }
        if (x[j] < thresh) {
          next
        }
        acc <- acc + x[j]
        if (acc > limit) break
      }
      acc
    }
    out <- sapply(seq_along(out), f)
    out
  }

  x0 <- c(0.1, 0.5, 0.6)
  expect_identical(fn(x0, 0.2, 0.8), c(0.0, 0.5, 1.1))
  expect_identical(fn(x0, 0.2, 0.4), c(0.0, 0.5, 0.5))

  set.seed(1)
  x <- runif(15)
  expect_quick_identical(
    fn,
    list(x0, 0.2, 0.8),
    list(x0, 0.2, 0.4),
    list(x, 0.2, 1.0)
  )
})

test_that("statement local closures support while loops + <<- host mutation", {
  fn <- function(n) {
    declare(type(n = integer(1)))
    x <- double(n)
    fill <- function() {
      i <- 1L
      while (i <= n) {
        x[i] <<- as.double(i)
        i <- i + 1L
      }
      NULL
    }
    fill()
    x
  }

  expect_identical(fn(1L), 1.0)
  expect_identical(fn(3L), c(1.0, 2.0, 3.0))
  expect_quick_identical(fn, list(1L), list(2L), list(3L), list(7L))
})

test_that("loop variables in local closures shadow host variables", {
  fn <- function(x) {
    declare(type(x = double(NA)))
    j <- 999L
    out <- double(length(x))
    f <- function(i) {
      acc <- 0.0
      for (j in seq_len(i)) {
        acc <- acc + x[j]
      }
      acc
    }
    out <- sapply(seq_along(out), f)
    list(j = j, out = out)
  }

  x1 <- c(1, 2, 3)
  x2 <- c(0, 0, 0)
  expect_identical(fn(x1), list(j = 999L, out = c(1, 3, 6)))
  expect_identical(fn(x2), list(j = 999L, out = c(0, 0, 0)))

  set.seed(1)
  x <- runif(10)
  expect_quick_identical(fn, list(x1), list(x2), list(x))
})

test_that("inline function calls are lowered correctly", {
  fn <- function(x) {
    declare(type(x = double(1)))
    y <- (function(a) a + 1)(x)
    y
  }

  expect_identical(fn(1), 2)
  expect_quick_identical(fn, list(1), list(5))
})

test_that("parenthesized closure calls work", {
  fn <- function(x) {
    declare(type(x = double(1)))
    f <- function(a) a * 2
    y <- ((f))(x)
    y
  }

  expect_identical(fn(3), 6)
  expect_quick_identical(fn, list(3), list(7))
})

test_that("local closures support NULL defaults via optional args", {
  fn <- function(x) {
    declare(type(x = double(1)))
    f <- function(a = NULL) {
      if (is.null(a)) {
        a <- x + 1
      }
      a * 2
    }
    f()
  }

  expect_translation_snapshots(fn)
  expect_identical(fn(2), 6)
  expect_quick_identical(fn, list(2), list(5))

  fn <- function(x) {
    declare(type(x = double(1)))
    f <- function(a = NULL) {
      if (is.null(a)) {
        a <- x + 1
      }
      a * 2
    }
    f(4)
  }

  expect_identical(fn(2), 8)
  expect_quick_identical(fn, list(2), list(5))
})

test_that("optional NULL defaults require a presence guard", {
  fn <- function(x) {
    declare(type(x = double(1)))
    f <- function(a = NULL) {
      if (!is.null(a)) {
        a <- x
      }
      a + x
    }
    f()
  }

  expect_identical(fn(2), numeric())
  expect_error(
    quick(fn),
    "optional argument\\(s\\) used without initializing when NULL: a"
  )
})

test_that("optional NULL defaults allow unconditional assignment", {
  fn <- function(x) {
    declare(type(x = double(1)))
    f <- function(a = NULL) {
      a <- x + 1
      a * 2
    }
    f()
  }

  expect_identical(fn(2), 6)
  expect_quick_identical(fn, list(2), list(5))
})

test_that("closure returning logical assigned to return variable", {
  fn <- function(x) {
    declare(type(x = double(NA)))
    check <- function(i) x[i] > 0.5
    out <- sapply(seq_along(x), check)
    out
  }

  x <- c(0.1, 0.6, 0.3, 0.9)
  expect_identical(fn(x), c(FALSE, TRUE, FALSE, TRUE))
  expect_quick_identical(fn, list(x))
})

test_that("sapply over scalar iterable works", {
  fn <- function(x) {
    declare(type(x = double(1)))
    out <- sapply(x, function(v) v * 2)
    out
  }

  expect_identical(fn(3), 6)
  expect_quick_identical(fn, list(3), list(5))
})

test_that("closure captures and shadows host variable on subscript assign", {
  fn <- function(x) {
    declare(type(x = double(NA)))
    modify <- function(i) {
      x[i] <- x[i] + 1
      x[i]
    }
    out <- sapply(seq_along(x), modify)
    out
  }

  x <- c(1, 2, 3)
  expect_identical(fn(x), c(2, 3, 4))
  expect_quick_identical(fn, list(x))
})

test_that("superassignment to non-existent variable errors", {
  expect_error(
    quick(function(x) {
      declare(type(x = double(NA)))
      modify <- function(i) {
        nonexistent[i] <<- 1
      }
      modify(1L)
      x
    }),
    "must resolve to an existing variable"
  )
})

test_that("closure with scalar indexing on scalar value via superassign", {
  fn <- function(x) {
    declare(type(x = double(1)))
    modify <- function() {
      x[1] <<- x[1] + 1
      NULL
    }
    modify()
    x
  }

  expect_identical(fn(5), 6)
  expect_quick_identical(fn, list(5), list(10))
})

test_that("closure expression results use stored input dimensions", {
  fn <- function(n, x) {
    declare(type(n = integer(1)), type(x = double(n)))
    n <- n + 1L
    step <- function() x + 1
    x <- (step())
    x
  }
  consumed <- function(n, x) {
    declare(type(n = integer(1)), type(x = double(n)))
    n <- n + 1L
    step <- function() {
      y <- x
      c(y, y)
    }
    sum(step())
  }
  arg <- function(n, x, y) {
    declare(type(n = integer(1)), type(x = double(n)), type(y = double(4)))
    n <- n + 1L
    step <- function(y) y + 1
    outer <- function(x, a) step(a) + step(a + 1)
    sum(step(x)) + sum(step(x + 1)) + sum(outer(y, x))
  }
  output <- function(x) {
    declare(type(x = double(n)))
    y <- x
    step <- function() y + 1
    step() + 1
  }
  x <- list(3L, c(1, 4, 9))
  expect_translation_snapshots(fn)
  expect_translation_snapshots(arg)
  expect_translation_snapshots(consumed)
  expect_quick_identical(fn, x)
  expect_quick_identical(consumed, x)
  expect_quick_identical(arg, list(3L, c(1, 4, 9), rep(0, 4)))
  expect_quick_identical(output, c(1, 4, 9))
})
