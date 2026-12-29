# quickr (development version)

- Repeated local edits to a captured array now keep earlier edits.
  Until the first local assignment runs, a closure sees changes to the
  enclosing variable, including a resize by another closure.
  In `x <- change(x)`, the call finishes before `x` becomes local.
  Constructors such as `double(length(x))` use the length of that local
  even if the enclosing array later changes size. A later assignment
  can supply the array's dimensions if an earlier one was skipped.
  A call or `sapply()` can also initialize a local declared with an
  `NA` axis. Mapping over that local uses its stored length.
  In a closure, `integer(k)` uses the current scalar `k`, including
  updates from earlier loop iterations. For `make <- function(n) integer(n)`,
  the result of `make(k)` is sized from `k`. If the caller must allocate
  the result and the size is known only inside the closure, quickr now
  reports a translation error.
  For an enclosing array declared with an `NA` axis, a whole assignment
  can resize the local copy independently.
  A first overwrite such as `for (i in seq_len(1L)) x <- 1` or
  `repeat { x <- 1; break }` can still create a scalar local when the
  enclosing `x` is an array.
  A parallel loop with one known iteration sees host writes that precede
  the first local edit. If the loop can repeat, quickr rejects writes to
  both the enclosing array and its conditional local copy in the same loop.

- After a change to `n`, `x <- (step())` and `sum(step())` now use the
  stored length of `x` when `step <- function() x + 1` and `x` was
  declared as `double(n)`.

- `any(rev(x))` and `all(rev(x))` now compile when `x` is a logical vector.

- `all(x | y, z)` now gives the same result as `all((x | y), z)`. In
  particular, `all(TRUE | FALSE, FALSE)` returns `FALSE`.

- A `for` loop now calls local sequence functions such as `seq_len` and
  `rev` once and iterates over the values they return. This also works
  for `rev(seq_len(n))` with a local `seq_len`.

- In `t(x) %*% b`, a local function named `t` now supplies the left operand.
  Previously quickr could transpose `x` without calling the function.

- `length(runif(n))` and `seq_along(runif(n))` consume the random draws
  even when the compiler can determine the length without them.

- `sum(rev(x[keep]))` now reverses the selected elements. In
  `sum(x[keep] + change())` the selection uses the values of both `x` and
  `keep` from before the call to `change()`.

- A local function now keeps changes to its arguments across loop iterations
  and starts each branch with the incoming value. For example, applying
  `v <- inc(v)` three times in a loop now increments `v` three times.

- Reads and replacements such as `x[(1L)]` and `x[i] <- v` now compile
  when `x` has length one and `i` is a valid scalar index. Literal starts
  of `seq()` and literal indices repeated a positive number of times by
  `rep.int()` are checked against known extents.

- Parentheses preserve the role of an index, including in
  `x[(rep.int(i, n))]`. Grouped ranges get the same checks as bare
  ranges. Pure nested selections such as `ifelse(x > 0, x, -x) + 1`
  can avoid allocating an intermediate array.

- Local closures can resize captured arrays with deferred dimensions
  using `out <<- numeric(n)` or `out <<- matrix(sum(out), n, 2L)`.
  The old contents and dimensions stay available while evaluating the fill.

- `c(numeric(n), change())` now uses the original length when `change()`
  modifies `n`.

- `c((integer(n)), 1)` now contributes exactly `n` zeros. Parentheses
  around a fill also preserve its length in `array()` and `matrix()`.

- In `x[rep.int(i, times)]`, changing `i` while evaluating `times` now
  leaves the repeated index unchanged.

- `sapply(seq_along(x), f)` now visits every element of `x` after its
  dimension variable changes. A local function named `seq_along` or
  `seq_len` supplies its actual values to the callback.

- `ifelse()` now uses the original selector and its stored length even
  when a branch changes the selector or reassigns a dimension variable.

- Subscripts now read the array and each index in order. For example,
  `x[i, change()]` uses the previous row if `change()` reassigns `i`.
  Replacement preserves the original array across writes in the indices.

- `runif()` now reads the count and lower bound before a later argument
  can change them. This also preserves the number of random draws.

- Matrix products and solves now read their inputs in R's order when a
  call changes a captured variable. For example, `crossprod(x, change())`
  now uses the same value of `x` as `t(x) %*% change()`.

- `sum()`, `prod()`, `min()`, `max()`, `any()` and `all()` now read each
  argument before later calls can change it. An error in a later argument
  of `min()` or `max()` no longer skips earlier random draws.

- Arithmetic, comparisons, `c()` and matrix multiplication now preserve
  earlier operands when a later call changes a captured variable. If
  `change()` sets `x` to 5 and returns 1, `x + change()` with `x = 2`
  now returns 3 instead of 6.

- A local call or `sapply()` callback can now read the old value of its
  destination through a helper. For example, reversing `x` with
  `x <- sapply(seq_along(x), function(i) backwards(i))` no longer overwrites
  elements that `backwards()` still needs.

- Assigning a local call or `sapply()` result to a closure formal now creates
  a local binding. Previously, `v <- inc(v)` could try to overwrite the
  read-only argument and fail to compile.

- Parentheses now preserve logical values and direct matrix writes.
  For example, `!(x)` compiles for a logical input, and `out <- (crossprod(x))`
  avoids an extra assignment to `out`.

- Passing a logical input to a local closure now works for both required
  and optional arguments. Previously the generated call could pass a
  Fortran logical value to a procedure expecting an integer.

- The C wrapper now distinguishes R bindings such as `sample.len.` and
  `result.dim.1.` from generated array sizes. These names could previously
  cause native compilation to fail.

- A local closure can now supply both a local logical value and a returned
  logical value, including through `sapply()`. Previously one call could
  change the Fortran argument type expected by another. Generated procedure
  names also avoid user names such as `closure1.`.

- Local closure arguments involving multi-argument `sum()` or `prod()` now
  fail at compilation when an operand needs a runtime shape check. This
  prevents the check from running when R would leave the argument unused.

- `declare(parallel())` and `declare(omp())` reject recognizable updates to
  shared scalar accumulators, and local closure calls that write captured
  scalars. Use serial loops for these updates; explicit parallel reductions
  remain unsupported (#98).

- `quick()` stores the original R function in its `original_fun` attribute.
  This preserves the function's body, defaults, attributes, and enclosing
  environment for inspection or saving and recompiling in another R session.

- Subscript replacement (`x[i] <- value`) now preserves the caller's input
  array and other arguments that share it. Replacement also compiles when
  the modified array is not returned.

- Matrix and array slices such as `x[lo:hi, , drop = FALSE]` and
  `x[i, , drop = FALSE]` now compile and retain all dimensions. A returned
  slice cannot depend on a range bound reassigned before the slice. With
  `drop = TRUE`, quickr drops axes known to have length one, including
  omitted axes and ranges wrapped in `rev()` or parentheses.
  Separate calls in a range such as `x[f():f(), ]` no longer imply that
  only one row is selected. This also preserves step validation for
  `seq()` subscripts.

- Elementwise operations now accept equally shaped empty arrays and scalar
  operations on empty arrays. Vector-matrix operations also accept empty rows
  or columns when the vector spans the matrix's rows. These cases preserve R's
  result type and dimensions, without generating nonempty checks. Unequal
  non-scalar shapes are still rejected; general recycling remains unsupported.

- Elementwise operations such as `x[lo:hi] - y[lo:hi]` now skip the runtime
  length check when both slices use the same bounds and stride. Unsliced
  axes still need matching extents.

- `ifelse()` with pure branches and proven matching shapes now avoids temporary
  masks and extra scans. Direct assignments also avoid a result temporary;
  selections nested in other expressions capture their result before later
  operands can change their inputs. Branches with effects or runtime shape
  checks retain conditional evaluation. Empty selectors now leave valid empty
  result storage for enclosing expressions.

- Supplied local closure arguments now accept safe dimension queries, numeric reductions,
  rounding, division, and `sqrt()` of a nonnegative literal
  or `abs()` expression. Effectful or runtime-guarded arguments remain unsupported.
  Compound arguments that read a captured binding modified by the callee now
  report an error instead of using a value evaluated before R would force it.
  Distinct bindings that share a name remain accepted, including nested formals.
  Argument expressions that capture an enclosing closure's formals or locals
  report a compile-time error; pass those values explicitly.
  Defaults retain their lexical bindings and captured-write checks. Defaults
  that depend on callee formals or assigned locals, or whose bindings are hidden
  at the call site, require explicit arguments.

- Local helpers such as `yes <- function() TRUE` now compile without an
  internal error, both as ordinary calls and in `&&` or `||` expressions.

- BLAS operations can write directly into an existing destination with symbolic
  dimensions. They check its stored extents before writing, avoiding a temporary
  result and copy. Deferred-shape destinations still resize through assignment.

- Direct `svd(x)$d` calls now request only singular values from LAPACK,
  avoiding unused singular-vector calculations, matrices, and a transpose.

- Scalar-fill constructors now allocate locals declared with `NA` extents
  before writing them, and resize those locals when the requested shape
  changes. Matching extents reuse the existing storage.

- Nested zero fills such as `array(numeric(k), dim = c(n, m))` and
  `matrix(integer(k), nrow = n, ncol = m)` avoid constructing and reshaping
  a source array. Ordinary assignments fill the destination directly; other
  consumers materialize only the result. Negative lengths and empty sources
  that would introduce missing values keep their existing errors.

- `cbind()` and `rbind()` accept independent dynamic common dimensions,
  including axes declared with `NA` or different symbolic names. Their actual
  extents are checked before binding; known mismatches remain compile errors,
  regardless of argument order.

- Matrix multiplication, `crossprod()`, `tcrossprod()`, `outer()`, and `%o%`
  now return correctly shaped empty matrices for zero-sized outputs. Empty
  outputs and zero contracted dimensions bypass BLAS; nonempty outputs from
  zero contracted dimensions are filled with zeros.

- Reductions accept named data arguments and an explicit `na.rm = FALSE`.
  Unsupported values of `na.rm` still report a compile-time error. Empty
  `sum()` and `prod()` calls return their usual identities.

- Numeric reductions honor logical masks on length-one inputs. A false mask
  gives `sum()` its empty identity of zero and `prod()` its identity of one.
  `min()` and `max()` ignore the empty selection when another argument
  contributes a value, and report an error when every selection is empty.

- `prod()` now returns double for integer and logical inputs, matching R.
  Values are converted before multiplication, so products such as
  `prod(c(50000L, 50000L))` no longer overflow an integer. This also applies
  to scalar, masked, and multi-argument products.

- Shape-preserving arithmetic, full-axis slices, and fixed-shape local copies
  retain input dimension proofs during translation. This removes equality checks
  already implied by the input declarations. Independent dynamic shapes and
  captured storage keep their runtime checks.

- Locals shared by conditional matrix operations and ordinary assignments
  retain their allocation. Skipping a `solve()` branch no longer leaves a
  later constructor assignment reading or writing unallocated storage.

- Generated packages register private C entrypoints, so a symbol exported by
  another loaded library cannot replace a quickr wrapper during registration.
  Registered names and standalone `quick()` compilation are unchanged.

- quickr now requires development S7 and uses its `:=` operator internally. Property definitions and package initialization use the current S7 APIs.

- Matrix assignments infer their output shape during recursive translation, removing a separate inference pass. Expressions such as `out <- crossprod(x + 1, y)` can write directly into the destination.

- Generated loops omit dimension-equality checks already enforced by input declarations, and calls to closures that cannot signal errors no longer check the shared error flag. Dynamic shape checks and error propagation remain in place where needed.

- Serial `for` loops over integer sequences now retain the last iteration's
  loop-variable value, including assignments made in the body. `break`, `next`,
  and nested loops that reuse the variable preserve R's behavior (#23).

- `sapply()` reads named iterables directly when the callback and output leave
  their storage unchanged, avoiding an allocation and full-input copy.
  Callbacks that write the iterable, including through nested closures or
  forwarded arguments, retain the copy. Computed iterables are still evaluated
  once before iteration.

- Local closures retain array extents when a formal or local shadows a
  dimension binding. Captured arrays, ordinary array arguments, matrix
  operations, and shape queries use stored dimensions. Supplied optional
  array arguments report an error when their inherited dimensions are shadowed.

- Unsupported-type errors are more specific: character declarations are
  rejected at `declare()`, complex ordering uses R's error message, and
  non-logical operands to `&` and `|` report the operator name.

- `print()` now compiles when logical values appear alongside integer values,
  including logical locals and arrays. Literal `cat("text\n")` labels also
  compile, including labels containing quotes.

* Repeated `quick()` compilations now reuse successful `R CMD config` results
  for the rest of the R session. Restart R after changing the compiler or
  Makevars configuration.

* Successful flang availability checks are now reused for the rest of the R
  session. Restart R after changing the flang toolchain.
- `c()` now accepts matrix and array arguments, flattening them in
  column-major order like R (previously `c(m)` for a matrix `m` errored
  with "all args passed to c() must be scalars or 1-d arrays"). `as.vector()`
  is now supported: it drops dimensions (mode `"any"`, the default,
  preserves the type; `mode = "double"`/`"integer"`/`"numeric"` coerce).

- Reassigning a variable now requires the new value's shape to be
  compatible with the declared shape, extending the existing rank check
  to every dimension: quickr cannot re-declare a Fortran variable the
  way R rebinds a symbol. A statically known mismatch (e.g.
  `x <- numeric(2); x <- numeric(3)`) is a compile-time error;
  symbolic dimensions are checked against stored array sizes, including
  when a closure shadows a dimension binding or the binding changes after
  allocation. Scalar fills with unresolved dimensions remain outside these
  checks. Previously such reassignments silently kept the old shape or
  produced invalid Fortran. This also covers reassignment between a scalar
  and an array in either direction: `x <- numeric(n); x <- 0` used to
  broadcast the scalar across every element, and assigning an array to a
  scalar variable used to keep only its first element, where R rebinds the
  symbol in both cases. Locals declared with unknown (`NA`) dims still
  reallocate on assignment, like R.

- `diag(x)` with a length-1 `x` as the only argument now builds the
  identity matrix of size `x`, matching R. Previously only a *literal*
  size took that path, so `diag(n)` with `n` declared `integer(1)`
  returned a 1x1 matrix containing `n` instead of the n-by-n identity —
  a silent divergence in both shape and values. As in R the size is
  `as.integer(x)`, so a `double` or `logical` `x` works and truncates
  toward zero (`diag(3.7)` is the 3x3 identity, as in R). Use
  `diag(x, nrow = 1L)` for a 1x1 matrix holding `x`. Supplying `names`
  explicitly also selects diagonal construction, matching R.

- `declare()` size expressions now accept `as.integer()`, which lowers to
  Fortran's `INT()` and to an integer cast in the generated C bridge.

- Elementwise operations (arithmetic, comparisons, `&`, `|`) now require
  operand lengths to match, unless one operand is a scalar or a vector is
  combined column-wise with a matrix whose rows it spans. R-style partial
  recycling was never implemented: expressions like `x + y` with
  `length(x) == 4`, `length(y) == 2` previously compiled to code that read
  out of bounds. Statically unequal lengths are now a compile-time error;
  lengths that cannot be verified at compile time are checked at run time.

- `1x1`-matrix operands now follow R's rules: in arithmetic against a
  vector of statically known length other than 1 they are treated as
  scalars and the result is a plain vector (which R allows, with a
  deprecation warning), while in comparisons and `&`/`|` they are treated
  as one-row matrices, so mismatched shapes are rejected — matching R,
  which raises an error. When the vector's length is only known at run
  time, the result's shape would depend on that value (R keeps the `1x1`
  dims for a length-1 vector and drops them otherwise), so arithmetic
  also takes the one-row-matrix rule: a runtime check requires length 1
  and the result is a `1x1` matrix; longer vectors raise an error where
  R would recycle. Previously a `1x1` matrix was scalarized in arithmetic
  and not shape-checked at all in comparisons and `&`/`|`, so e.g.
  `x < m` with `m` a `1x1` matrix failed to build with a Fortran rank
  mismatch instead of a quickr error, an operand needing a cast failed to
  build even in arithmetic, and a symbolic-length `x + m` returned a plain
  vector where R returns a `1x1` matrix.

- `&&` and `||` now short-circuit: the right operand is evaluated only
  when the left side does not decide the answer, so idioms like
  `while (i <= n && x[i] > 0)` are safe. Operands must still be length-1
  logical values; numeric coercion and `NA` semantics remain unsupported.
  Assignment expressions, loop bindings, and declarations inside these
  operands are rejected; use separate statements.
  `print()` remains a statement-only operation.

- Infinite literals now produce a clear diagnostic. Inside `&&` and `||`,
  it is deferred until the operand is reached. Skipped `Inf` or `-Inf`
  operands no longer cause a Fortran compilation error. This does not add
  support for evaluating infinite literals or change infinite values
  passed as arguments.

- `while` conditions now re-evaluate hoisted expressions each iteration;
  `repeat` loops evaluate hoisted body expressions on each pass.

- `solve(a, b)` now requires a square `a`, matching R. A rectangular `a`
  previously fell through to a least-squares solve (dgels), returning an
  answer where R raises `'a' (m x n) must be square`. Statically
  rectangular systems are now a compile-time error; when squareness is not
  known at compile time it is checked at run time. Use `qr.solve()` for
  least-squares solutions of rectangular systems (unchanged).

# quickr 0.3.0

This release adds major new support for linear algebra, local functions,
`sapply()`, and OpenMP parallelism, along with a broad round of reliability,
compatibility, and compiler/runtime improvements.

## Major new features

### Matrix and linear algebra support

- Added initial matrix / linear algebra support from base R, using the same
  BLAS/LAPACK as R. Supported operations now include `%*%`, `t()`,
  `crossprod()`, `tcrossprod()`, `outer()` with `FUN = "*"`, `%o%`,
  `forwardsolve()`, `backsolve()`, `diag()`, `chol()`, `chol2inv()`,
  `solve()`, and `qr.solve()`. (#77, #79, @mns-nordicals)

- This also adds support for:

  - `drop()` for rank 0-2 inputs, including singleton matrices.
  - `svd()` results via `$d`, `$u`, and `$v`, whether accessed from
    `s <- svd(x)` or directly as `svd(x)$d`, `svd(x)$u`, or `svd(x)$v`.
  - `.Machine$double.eps`.

### Local closures and `sapply()`

- Added support for local closures inside compiled functions, including
  `sapply()` lowering with host association for captures and support for
  `simplify = "array"` for higher-rank outputs.

- Example:

  ```r
  f <- function(i) x[i] + 1.0
  out <- sapply(seq_along(out), f)
  ```

* This lowering matches R’s copy-on-modify semantics: modifying variables from
  the parent scope triggers a copy in the local closure scope.

* Added support for superassignment (`<<-`) inside local closures, including
  subset targets such as `x[i] <<- ...`, to explicitly mutate variables in the
  enclosing quick function scope. For example:

  ```r
  apply_boundary_conditions <- function() {
    temp[1, ] <<- 0
    temp[nx, ] <<- 0
    temp[, 1] <<- 0
    temp[, ny] <<- 0
    NULL
  }
  apply_boundary_conditions()
  ```

* Local closures also support optional arguments with `NULL` defaults,
  with validation to ensure optional arguments are initialized via `is.null()`
  before use.

### Parallel execution

* Added OpenMP parallelization via `declare(parallel())` / `declare(omp())`
  for supported `for` loops and `sapply()` calls.

### Binding and iteration

* Added support for `cbind()` and `rbind()` for rank-0/1/2 inputs, with scalar
  recycling only and strict length checks for non-scalar inputs.

* Improved lowering for `for (... in <iterable>)`, including value iteration
  such as `for (v in x)`, and support for `rev()` wrappers on supported
  iterables.

## Language and runtime additions

* Added support for throwing errors with `stop()`. (#86)

* Added support for `as.integer()` coercion from `double`, `logical`, and
  `integer` values. `double` inputs are truncated toward 0.

* Added support for `tanh()` as a unary intrinsic.

* Added support for `rev()` for reversing rank-0/1 vectors, including bind(c)
  logicals, preserving `NA` storage where possible.

* Added support for `abs()` in size expressions used by `declare(type(...))`,
  for example:
  `declare(type(x = integer(abs(end - start) + 1L)))`.

* Improved support for `array(data = ..., dim = ...)` for shape construction in
  user code.

## Compiler and lowering improvements

- quickr now supports nested compilation scopes with local declaration
  emission, enabling block-scoped temporaries and local closures lowered to
  internal procedures under `contains`.

  - This helps in two ways. First, in large compiled functions, declared intermediate
    results no longer need to stay live for the full duration of the function,
    which can reduce peak memory use.

  - Second, it improves handling of large temporaries across compilers. In
    particular, LLVM flang may place temporary arrays on the stack by default,
    which can cause problems when those temporaries are large. This work also
    led to better control over when temporaries need to be emitted as
    heap allocatable.

* Example of a block-scoped temporary used for expression subscripting:

  ```r
  out[1] <- ifelse((x > 0.0)[2, 3], 1.0, 0.0)
  ```

## Reliability, compatibility, and diagnostics

* Added extensive tests and snapshots covering local closures, `sapply()`,
  block-scoped temporaries, and package compilation behavior, including
  internal procedure name collisions.

* Fixed `[` subsetting on scalars with both `drop = TRUE` and `drop = FALSE`,
  simplifying to Fortran scalars so subsetted scalars in reductions such as
  `min(m[1, 1], m[2, 1])` no longer emit `minval` on scalars. (#64)

* Fixed nested scalar `min()` / `max()` in reductions, so clamp-style
  expressions like `min(max(x[i], lo), hi)` work reliably.

* Fixed an issue where subsetting logical arrays could fail when compiling
  quick functions, for example `(x > 0)[2, 3]`. (#68)

* Fixed a crash when compiling chained or fall-through assignments such as
  `a <- b <- 1`. (#60)

* `quick()` now supports dotted symbols such as `foo.bar` for arguments,
  locals, and loop variables. Conflicting names that map to the same Fortran
  symbol now error, since Fortran is case-insensitive.

* Fixed C bridge size checks for dotted argument names used in
  `declare(type(...))` size expressions, for example
  `type(x = double(foo.bar))`.

* `quick()` now gives a helpful error when a function argument is used without
  being declared through `declare(type(arg = ...))`.

* Fixed an error in invalid subscript arity reporting, for example
  `x[1, 2, 3]` on a matrix now errors cleanly instead of failing while
  formatting the message.

## Breaking changes

* Vector-matrix recycling in arithmetic is now restricted to recycling along
  the first axes only.

## Platform and toolchain

* Lowered the minimum supported R version to 4.3.0 and added a backport of
  `declare()` for R < 4.4.0. (#67)

* On macOS, quickr will use LLVM flang (`flang-new`) for compilation when
  available, for example after `brew install flang`. This is optional and can
  be disabled with `options(quickr.prefer_flang = FALSE)`.

# quickr 0.2.1

- Added support for `!` and unary `-` and `+` (#49, @mns-nordicals)

- Functions can now return multiple arrays in a `list()`, optionally
  named (#49, @mns-nordicals).

- Updates for changes in the R-devel C API (#61)

# quickr 0.2.0

- Internal utility `r2f()` print method now shows the generated `c_bridge`
  for translated subroutines.

- Added support for `nrow()`, `ncol()` and `dim()` (#21, @mikmart).

- Added support for `runif()` with integration to R's RNG (#22, #45).

- Added support for `while`, `repeat`, `break`, `next`.

- Added support for `%%` and `%/%`.

- Added support for expression return values.

- Fix passing a scalar (rank-0) arg to reduction intrinsics
  (min, max, prod, sum).

- Fixed an issue where `/` might perform integer division if one of the operands
  is an integer type (#33, #41).

- Fixed an issue with dll symbol registration when
  `quick()` is used in a package (#19).

- Fixed segfault encountered on Windows with variable sized arrays.

- Added workaround for cases where the compiler error message might not
  display correctly in RStudio.

- Improved error message when using case-sensitive variable names
  (#18, #36, #39)

- Added `AGENTS.md` and `scripts/setup_codex.sh` to enable the ChatGPT/Codex
  agent to run tests in a docker container configured without internet access.


# quickr 0.1.0

* Initial CRAN submission.
