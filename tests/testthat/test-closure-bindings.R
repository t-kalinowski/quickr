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

test_that("a host write and a single read leave the local shape independent", {
  fn <- function(x) {
    declare(type(x = double(3)))
    edit <- function() {
      for (i in 1L:2L) {
        x[i] <<- 9
        x <- 1
      }
      x
    }
    once <- function() {
      for (i in seq_len(1L)) {
        x <- sum(x)
      }
      x
    }
    value <- edit()
    total <- once()
    list(x, value, total)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, c(1, 2, 3))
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

test_that("a loop exit keeps the assignments that reached it", {
  fn <- function(x, skip) {
    declare(type(x = double(3)), type(skip = logical(1)))
    once <- function() {
      repeat {
        x <- sum(x)
        break
      }
      x
    }
    last <- function() {
      for (i in 1L:2L) {
        x <- i
        if (skip) {
          next
        }
        x <- i + 1L
      }
      x
    }
    early <- function() {
      for (i in 1L:2L) {
        if (skip) {
          next
        }
        x <- c(4, 5, 6)
      }
      x
    }
    a <- once()
    b <- last()
    z <- early()
    list(a, b, z)
  }
  expect_translation_snapshots(fn)
  x <- c(1, 2, 3)
  expect_quick_identical(fn, list(x, TRUE), list(x, FALSE))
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

test_that("a capture follows host updates until the first local assignment", {
  fn <- function(x, flag) {
    declare(type(x = double(3)), type(flag = logical(1)))
    edit <- function() {
      if (flag) {
        x[1L] <<- 9
        for (i in seq_len(2L)) {
          x[i] <- x[i] + 1
        }
      }
      x[2L] <<- 8
      x
    }
    y <- edit()
    list(x, y)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(c(1, 2, 3), TRUE), list(c(1, 2, 3), FALSE))
})

test_that("a loop source can change the capture before its first edit", {
  fn <- function(x) {
    declare(type(x = double(3)))
    start <- function() {
      x[1L] <<- 9
      1L
    }
    edit <- function() {
      for (i in seq_len(start())) {
        x[i] <- x[i] + 1
      }
      x
    }
    y <- edit()
    list(x, y)
  }
  expect_quick_identical(fn, c(1, 2, 3))
})

test_that("a local write changes which value a superassignment reads", {
  fn <- function(x) {
    declare(type(x = double(1)))
    edit <- function() {
      for (i in seq_len(3L)) {
        x <<- x + 1
        x <- x + 2
      }
      x
    }
    y <- edit()
    list(x, y)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, 10)
})

test_that("matrix products keep their input after a captured matrix becomes local", {
  fn <- function(x) {
    declare(type(x = double(2, 2)))
    edit <- function() {
      for (i in seq_len(2L)) {
        x[1L, 1L] <<- 3
        x <- x %*% x
      }
      x
    }
    y <- edit()
    list(x, y)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, matrix(as.double(1:4), 2))
})

test_that("a loop counter shadows a changing host only on the taken path", {
  fn <- function(x, flag) {
    declare(type(x = integer(1)), type(flag = logical(1)))
    count <- function() {
      if (flag) {
        for (x in seq_len(3L)) {
          y <- x
        }
      }
      x <<- 9L
      x
    }
    y <- count()
    list(x, y)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(10L, TRUE), list(10L, FALSE))
})

test_that("callback input storage uses the captured array's entry size", {
  fn <- function(x, flag) {
    declare(type(x = double(n)), type(flag = logical(1)))
    edit <- function() {
      if (flag) {
        x <- sapply(x, function(a) a + 1)
      }
      x[1L] <<- 8
      x
    }
    y <- edit()
    list(x, y)
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(c(1, 2, 3), TRUE), list(c(1, 2, 3), FALSE))
})

test_that("a conditional local cannot bypass a nearer enclosing argument", {
  fn <- function(x, z, flag) {
    declare(type(x = double(1)), type(z = double(1)), type(flag = logical(1)))
    outer <- function(x) {
      edit <- function() {
        if (flag) {
          x <- x + 1
        }
        x <<- 8
        x
      }
      edit()
    }
    outer(z)
  }
  expect_error(
    quick(fn),
    "cannot capture `x` from an enclosing local closure",
    fixed = TRUE
  )
})

test_that("a forwarded capture can still read the enclosing binding", {
  fn <- function(x, flag) {
    declare(type(x = double(1)), type(flag = logical(1)))
    change <- function() {
      x <<- 5
      1
    }
    add <- function(value) value + change()
    forward <- function(value) add(value)
    edit <- function() {
      answer <- add(x)
      if (flag) {
        x <- 8
      }
      x <<- 2
      again <- forward(x)
      x <<- 9
      c(answer, again, x)
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(2, TRUE), list(2, FALSE))
})

test_that("a call cannot force a compound argument before a captured write", {
  fn <- function(x, flag) {
    declare(type(x = double(1)), type(flag = logical(1)))
    change <- function(value) {
      x <<- 5
      value
    }
    edit <- function() {
      if (flag) {
        x <- 8
      }
      change(x + 1)
    }
    edit()
  }
  expect_error(
    quick(fn),
    "which the callee may modify before forcing the argument",
    fixed = TRUE
  )
})

test_that("callbacks keep their input when a capture can still alias it", {
  fn <- function(x, flag) {
    declare(type(x = double(3)), type(flag = logical(1)))
    change <- function(value) {
      x[2L] <<- 9
      value
    }
    edit <- function() {
      if (flag) {
        x[2L] <- 8
      }
      y <- sapply(x, change)
      y
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(c(1, 2, 3), TRUE), list(c(1, 2, 3), FALSE))
})

test_that("a conditional capture follows reallocations until it is local", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    edit <- function() {
      x <<- c(10, 20)
      total <- sum(x)
      x <<- c(1, 2, 3)
      if (flag) {
        x[1L] <- x[1L] + 1
      }
      x[2L] <<- 8
      total + sum(x)
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, TRUE, FALSE)
})

test_that("a callback edits the current length after a sibling resizes the host", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    resize <- function() {
      x <<- c(6, 7, 8, 9)
      NULL
    }
    edit <- function() {
      resize()
      if (flag) {
        x <- sapply(x, function(a) a + 1)
      }
      x <<- c(10, 20)
      sum(x) + length(x)
    }
    edit()
  }
  expect_quick_identical(fn, TRUE, FALSE)
})

test_that("a private array can resize independently of its host", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    edit <- function() {
      if (flag) {
        x <- c(10, 20)
      }
      x[1L] <<- 9
      sum(x)
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, TRUE, FALSE)
})

test_that("fills and calls size a private array from the replacement", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    pair <- function() c(10, 20)
    edit <- function() {
      if (flag) {
        x <- double(length(x) + 1L)
      }
      x[1L] <<- 9
      first <- sum(x) + length(x)
      x <- sapply(seq_len(3L), function(i) as.double(i))
      second <- sum(x) + length(x)
      x <- pair()
      c(first, second, sum(x))
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, TRUE, FALSE)
})

test_that("a singleton callback can resize a local with a stable host", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    edit <- function() {
      if (flag) {
        x <- sapply(seq_len(1L), function(i) as.double(i))
      }
      sum(x) + length(x)
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, TRUE, FALSE)
})

test_that("a call reads its argument before the destination becomes local", {
  fn <- function(x, flag) {
    declare(type(x = double(1)), type(flag = logical(1)))
    change <- function(value) {
      x <<- 5
      value
    }
    edit <- function() {
      if (flag) {
        x <- change(x)
      }
      x <<- 9
      x
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(2, TRUE), list(2, FALSE))
})

test_that("calls size their output from the current local after a resize", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    inc <- function(v) v + 1
    edit <- function() {
      x <<- c(6, 7, 8, 9)
      if (flag) {
        x[1L] <- 1
      }
      x <<- c(10, 20)
      x <- inc(x)
      x <- (inc(x))
      sum(x) + length(x)
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, TRUE, FALSE)
})

test_that("constructors use the current length of a conditional capture", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    change <- function(value) {
      x[2L] <<- 9
      value
    }
    edit <- function() {
      if (flag) {
        x[1L] <- 1
      }
      x <<- c(10, 20)
      saved <- double(length(x))
      diagonal <- diag(length(x))
      mapped <- sapply(x, change)
      c(
        length(saved),
        length(double(length(x))),
        nrow(diagonal),
        length(mapped),
        sum(mapped)
      )
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, TRUE, FALSE)
})

test_that("a constructor reads the current scalar capture", {
  fn <- function(k, flag) {
    declare(type(k = integer(1)), type(flag = logical(1)))
    edit <- function() {
      if (flag) {
        k <- 3L
      }
      k <<- 9L
      y <- integer(k)
      length(y)
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, list(2L, TRUE), list(2L, FALSE))
})

test_that("an array keeps the size supplied by a writable scalar argument", {
  fn <- function(n, flag) {
    declare(type(n = integer(1)), type(flag = logical(1)))
    inc <- function(v) v + 1L
    edit <- function(k) {
      before <- integer(k)
      if (flag) {
        k <- 3L
      }
      y <- integer(k + 1L)
      k <- 9L
      z <- inc(y)
      c(length(before), length(y), length(integer(k)), sum(z), sum(inc(y)))
    }
    edit(n)
  }
  expect_quick_identical(fn, list(2L, TRUE), list(2L, FALSE))
})

test_that("a later scalar write supplies the size on the next iteration", {
  fn <- function(k) {
    declare(type(k = integer(1)))
    edit <- function() {
      extra <- 2L
      total <- 0L
      for (i in seq_len(2L)) {
        y <- integer(k + extra)
        total <- total + length(y)
        k <<- k + 1L
        extra <- extra + 1L
      }
      total
    }
    edit()
  }
  expect_quick_identical(fn, 2L)
})

test_that("a saved count still refers to its original input under a shadow", {
  fn <- function(n) {
    declare(type(n = integer(1)))
    k <- n
    make <- function() integer(k)
    read <- function(n) length(integer(k))
    c(length(make()), read(7L))
  }
  expect_quick_identical(fn, 3L)
})

test_that("a result uses the scalar argument before a later local shadows it", {
  fn <- function(k) {
    declare(type(k = integer(1)))
    make <- function(n) {
      y <- integer(n)
      n <- n + 1L
      y
    }
    first <- make(k)
    c(length(first), length(make(k + 1L)), length(make(1L)))
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, 2L, 0L)
})

test_that("a callback result can be sized from an unchanged input", {
  fn <- function(k) {
    declare(type(k = integer(1)))
    out <- sapply(seq_len(2L), function(i) integer(k))
    out
  }
  expect_quick_identical(fn, 3L)
})

test_that("a caller cannot infer an array size computed only inside the closure", {
  fn <- function(k, flag) {
    declare(type(k = integer(1)), type(flag = logical(1)))
    edit <- function() {
      if (flag) {
        k <- 3L
      }
      k <<- 9L
      y <- integer(k)
      y
    }
    sum(edit())
  }
  mapped <- function(k, flag) {
    declare(type(k = integer(1)), type(flag = logical(1)))
    out <- sapply(seq_len(2L), function(i) {
      if (flag) {
        k <- 3L
      }
      integer(k)
    })
    sum(out)
  }

  for (f in list(fn, mapped)) {
    expect_error(
      quick(f),
      "closure result dimensions must be known to the caller"
    )
  }
})

test_that("a fill can allocate after an earlier assignment was skipped", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    edit <- function() {
      if (flag) {
        x[1L] <- 1
      }
      if (flag) {
        y <- double(length(x))
      }
      y <- double(length(x))
      sum(y)
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, FALSE, TRUE)
})

test_that("each writer can initialize a local whose first assignment was skipped", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    pair <- function() c(10, 20)
    edit <- function() {
      if (flag) {
        x[1L] <- 4
        a <- b <- mapped <- double(length(x))
        diagonal <- diag(length(x))
      }
      a <- c(5, 6)
      b <- pair()
      mapped <- sapply(seq_len(4L), function(i) as.double(i))
      diagonal <- diag(2L)
      c(sum(a), sum(b), sum(mapped), sum(diagonal), sum(x))
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, FALSE, TRUE)
})

test_that("calls can supply the first shape of a declared local", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(y = double(NA)), type(z = double(NA)))
    pair <- function() c(10, 20)
    if (flag) {
      y <- z <- c(1, 2, 3)
    }
    y <- pair()
    z <- sapply(y, function(v) v + 1)
    indexed <- sapply(seq_along(y), function(i) y[i] + 1)
    c(sum(y), sum(z), sum(indexed))
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, FALSE, TRUE)
})

test_that("a named call result keeps its size after a capture changes", {
  fn <- function(flag) {
    declare(type(flag = logical(1)), type(x = double(NA)))
    x <- c(1, 2, 3)
    inc <- function(v) v + 1
    edit <- function() {
      if (flag) {
        x[1L] <- 5
      }
      x <<- c(10, 20)
      first <- inc(x)
      second <- (inc(x))
      x <<- c(1, 2, 3, 4)
      c(sum(first), sum(second), length(double(length(first))))
    }
    edit()
  }
  expect_translation_snapshots(fn)
  expect_quick_identical(fn, TRUE, FALSE)
})
