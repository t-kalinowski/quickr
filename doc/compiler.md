# Following a translation through quickr

Start with [`new_fortran_subroutine()`](../R/subroutine.R). Both [`quick()`](../R/quick.R) and [`compile_package()`](../R/compile-package.R) use it. It normalizes the function body, identifies the return bindings, lowers the statements and builds a manifest. The Fortran renderer and the C wrapper share the resulting argument order.

The input tree is an R expression. During lowering, a [`Fortran`](../R/classes.R) object carries the generated code, the R expression and, for a value, a `Variable` with its mode and dimensions. A statement can produce code without a value. A handler that writes directly into the caller's destination records `writes_to_dest` so the assignment can omit the copy.

## Where to make a change

| Question                                     | Start here                                                                                                                                                                                                |
| -------------------------------------------- | --------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Which function does a call name?             | [`r2f()`](../R/r2f-aab-core.R) gives local closures precedence. The [registry](../R/r2f-aaa-registry.R) matches arguments for registered calls.                                                           |
| What must run before this expression?        | [`new_hoist()`](../R/hoist.R) owns ordered code, temporary storage and guard information for a statement.                                                                                                 |
| Which statement gets a parallel directive?   | [`compile_statements()`](../R/r2f-statements.R) carries it across declarations within one sequence. The target consumes it.                                                                               |
| Which binding does a read or write refer to? | [Scope construction](../R/scope.R) sets the links. [Binding lookup](../R/scope-helpers.R) resolves identity and stored dimensions. [Naming](../R/scope-names.R) handles generated identifiers.            |
| When can a closure argument be evaluated?    | [Argument matching](../R/closure-arguments.R) tracks the expression and scope of each actual and default. Check the callee's writes before accepting eager evaluation.                                    |
| What does a procedure read or change?        | [Call registration](../R/scope-effects.R) passes captured reads, writes and error use to the caller. [Loop lowering](../R/r2f-control-flow.R) considers only writes recorded while lowering that loop. |
| Where is an array allocated?                 | [Storage policy](../R/storage.R) distinguishes block temporaries, ordinary local assignments and conditional BLAS writes. The [manifest](../R/manifest.R) supplies declarations and prologue allocations. |
| What crosses the native boundary?            | [Return bindings](../R/returns.R) retain list names and duplicates. The [C wrapper](../R/c-wrapper.R) checks inputs, allocates each new result once and constructs the R return value.                    |

## Adding an operation

Start with a nearby handler such as [`rev()`](../R/r2f-rev.R). Keep operand validation, type inference and Fortran syntax in the handler. Lower a single operand through `r2f()` with the statement's hoist. For operands evaluated in order, use [`lower_operands_in_order()`](../R/hoist.R). Conditional operands need their own branches.

The default operand is a value. A consumer that needs a different representation passes `use` to `r2f()`. A handler that needs to know the operation or use declares `request` after `...`. The dispatcher supplies `request$op` and `request$use` for that call alone.

| Use | Example | What the consumer can accept |
| --- | --- | --- |
| `value` | `rev(numeric(n))` | An expression with its full shape |
| `assignment` | `x <- numeric(n)` | A scalar to broadcast into the destination |
| `fill` | `c(numeric(n), 1)` | A scalar with a count that the constructor supplies |
| `index` | `x[(i:j)]` | A section in a subscript |
| `reduction` | `sum(x[keep] + 1)` | A value with an optional mask |
| `loop` | `for (i in seq_along(x))` | Bounds for a Fortran loop |
| `reverse_loop` | `for (i in rev(seq_len(n)))` | Bounds in reverse order |

[Parentheses](../R/r2f-core-handlers.R) forward the request and preserve the translated value's properties. For example, `!(x)` needs the same single conversion from integer storage as `!x`. In `x[i + j]`, the addition receives the index request and asks for ordinary values for `i` and `j`.

Record shared [builtin facts](../R/builtin-facts.R) once. For example, `abs` takes one argument and is pure arithmetic. Each consumer checks what else it needs. The short-circuit handler can evaluate `abs(x) > 0` eagerly when `x` is a scalar double. A supplied closure argument can use `sqrt(abs(x))` because the argument to the square root is nonnegative. A local definition of `abs` invalidates both shortcuts.

Check `is_builtin_call()` before taking a shortcut based on a name. In `t(x) %*% b` a builtin transpose can become a [BLAS flag](../R/r2f-matrix-parse.R). A local `t` must run. Similarly, [`resolve_for_source()`](../R/r2f-iterables-helpers.R) resolves `rev(seq_len(n))` before binding the loop variable. A builtin sequence can supply bounds. A local `seq_len` runs once and supplies [values to visit in reverse](../tests/testthat/_snaps/for-iterables.md).

Group expressions so a parent can embed them safely. For example, `all(x | y, z)` combines two operands with `.and.`. The [elementwise operator](../R/r2f-logical.R) supplies a grouped `.or.` expression. A consumer that requires a Fortran logical, such as `any(rev(x))`, uses `booleanize_logical_as_int()` because a reversed section can still refer to integer storage.

## Tracing a change

### A read followed by a write

In `x + change()`, let `x` start at 2 and let `change()` set it to 5 and return 1. Translating the name `x` produces text. The generated addition would read 5 if the call ran first.

[`capture_operands()`](../R/hoist.R) lowers each operand once into a buffer. The first has a pending read of the root binding for `x`. The second has a call that writes the same binding. `replay_operands()` saves 2 before emitting the call. The addition then returns 3. An unrelated write or a complete operand already stored in a temporary needs no copy. See the [generated examples](../tests/testthat/_snaps/operand-order.md).

Use `lower_ordered()` when an operand needs extra information such as a transpose flag. A handler with its own evaluation order can capture operands and consume them at different points. For example, the [reduction handler](../R/r2f-reductions.R) can consume each argument of a dynamic minimum before evaluating the next one.

### A reduction over selected elements

In `sum(x[keep] + 1)`, [`lower_selection_pair()`](../R/r2f-operators-helpers.R) requests reduction operands. The [subscript](../R/r2f-subscript.R) returns `x` with `keep` in `@mask`. Adding a scalar preserves the selection, so `sum` can use the mask directly. Two operands selected by the same mask can share it.

Change `1` to a call that writes `keep`. Now `save_operand()` packs the selected values before the call. Even if the data is a temporary, the operand still needs to read the mask. In `sum(rev(x[keep]))`, `rev` asks for an ordinary value, so the subscript packs before reversal. The [snapshots](../tests/testthat/_snaps/hoist-mask.md) show which expressions allocate a temporary.

### A consumer that uses only the shape

Fortran can evaluate `size` without computing any array elements. In `length(runif(n))` that would skip the draws. [`lower_shape_operand()`](../R/r2f-dimensions.R) uses ordered lowering to finish pending draws before asking for a shape. The temporary belongs to the statement that needs it, including [inside a conditional branch](../tests/testthat/_snaps/runif.md).

### A lazy operand with effects

Consider `flag && predicate()` where the predicate draws one random number and then fails. The [short-circuit handler](../R/r2f-logical.R) evaluates the left side unconditionally. It lowers the effectful right side with deferred errors inside a branch. With a false flag there is no draw. With a true flag the draw precedes the diagnostic.

Use `hoist$capture()` to buffer code that needs the current statement's temporaries. Replay through `replay_into()` so a runtime guard travels with the code. Use `capture_block()` when a branch needs a shorter temporary lifetime. If a later operand fails to translate, ordered lowering preserves earlier effects before the branch reports the diagnostic.

The binding analysis can inspect a loop source to count iterations. If parsing the source fails, leave the diagnostic to the loop statement. Otherwise a failure in `seq(1L, 2L, by = 0L)` can discard the [draw that precedes the loop](../tests/testthat/_snaps/closure-deferred-errors.md). See also the [conditional snapshots](../tests/testthat/_snaps/codegen-conditionals.md).

### A closure argument inside a loop

The [assignment handler](../R/r2f-assign.R) resolves the target in the current frame and reserves its native name. For a straight-line first assignment `v <- inc(v)` inside a function with formal `v`, the call reads the argument. `finish_assignment()` installs the new local after lowering the right-hand side.

Put the assignment in a loop. A single call site now needs the argument on the first iteration and the previous result on later iterations. The [binding analysis](../R/closure-bindings.R) tracks which assignments hold on every path. A name is definitely assigned after an `if` when every arm that reaches the next statement assigns it. A loop can run zero times. When a read can see either binding, the procedure initializes one [writable local](../tests/testthat/_snaps/closure-bindings.md) for the argument. Calls, callbacks and replacements all use that local.

### A capture that can change

For a captured `x`, first check whether a read can still reach the enclosing binding. In `for (i in seq_len(1L)) x <- 1`, the loop establishes a new scalar even if the enclosing `x` is an array. A possibly empty source or an early `break` can leave the original value visible.

The [loop visitor](../R/closure-bindings.R) tracks definite assignments on three paths. A statement can reach the next statement, leave the loop through `break`, or skip to the next iteration through `next`. Each loop consumes its own exits. In `repeat { x <- sum(x); break }`, the sum reads the enclosing array and the break carries the new scalar out of the loop. No iteration reads that scalar as an array.

For a fixed array, consider `x[1L] <<- 9` followed by a loop that edits `x[i]` locally. If the host stays unchanged after the update, `bind_captures()` inserts one copy between the update and the loop. Plain braces preserve that order.

When the enclosing value can still change or either array can resize, [the first local write that runs](../vignettes/quickr-semantics.Rmd) determines which binding subsequent reads see. For a partial edit, `local_write()` copies the current value and switches the pointer to the copy. For a whole replacement, [`assign_local_value()`](../R/r2f-assign.R) can store the complete result directly in private storage.

For `add(x)`, the formal refers to the caller's binding. If that binding can still refer to the host, [`possible_host_binding()`](../R/scope-effects.R) follows the alias when checking for writes. In `add <- function(value) value + change()`, this preserves the value read before `change()` overwrites the host. The original binding still identifies overlapping inputs and outputs.

Now let `change <- function(value) { x <<- 5; value }`. In `x <- change(x)` the call can change the host before it reads the argument. Keep the binding in place until the call returns and the error check succeeds. The [procedure declarations](../R/closure-procedure.R) mark both sides of a possible alias as `target` so that the compiler can see the write through the other name. See the [bare argument and forwarding examples](../tests/testthat/_snaps/closure-bindings.md).

### A parallel loop that edits a capture

In a [parallel loop](../tests/testthat/_snaps/parallel-declare.md) over `seq_len(1L)` only one worker can run the body. It copies at the local edit, so `x[1L] <<- 9` can affect a later `x[1L] <- x[1L] + 1` in the same iteration.

When the loop can repeat, the [OpenMP directives](../R/parallel.R) prepare the pointer before starting workers. A worker that runs `x[i] <<- 9` can still read 9 through a pointer to the host. For a local edit, prepare a copy before the loop and combine a logical flag across workers. If no iteration wrote the array and there was no earlier local write, discard the copy and keep reading the enclosing variable.

The first local edit reads the entire host array, so any write to that array in another iteration could affect the copy. `check_openmp_captured_writes()` compares the loop's host writes, including those from called procedures, with its local edits and rejects this dependency.

### A constructor after a resize

An enclosing array declared with an `NA` axis can move. Until a local write, [`read_capture()`](../R/closure-bindings.R) associates the pointer with the current array at each read. The local copy can resize independently. [`is_deferred_local()`](../R/sizes.R) gets this fact from the declaration even when a read supplies an exact size.

If `x` has three elements, `x <- double(length(x) + 1L)` saves the new length of four before resizing private storage. For `x <- pair()` or an `sapply()` result, `assignment_output()` sizes the temporary from the [replacement](../tests/testthat/_snaps/closure-bindings.md). Fixed outputs keep their shape checks.

For `saved <- double(length(x))`, the [constructor](../R/r2f-constructors.R) supplies the statement context to [`r2size()`](../R/sizes.R) because the size expression itself reads `x`. The [storage inquiry](../R/scope-helpers.R) carries `at_use = TRUE` when it depends on a pointer that the statement must first associate. [Allocation](../R/storage.R) waits until that read. A later `length(saved)` uses the storage of `saved` even if `x` has changed again.

### A scalar count inside a closure

Consider `if (flag) k <- 3L`, then `k <<- 9L`, then `y <- integer(k)`. The constructor reads the scalar through the current binding. The array has three elements if the first assignment ran and nine otherwise. A write at the end of a loop can also change the count on the next iteration. [`size_available_on_entry()`](../R/sizes.R) decides whether the declaration can use an unchanged input or initializer. When it cannot, the writer uses the scalar at the statement.

For `make <- function(n) integer(n)`, the caller of `make(k)` can supply the size from `k`. The [call site](../R/r2f-closures.R) and [declaration emitter](../R/manifest.R) both use `declared_dim()` to follow stored dimensions back to a visible source. A closure can pass `y` to another function, which can use the allocated array’s dimensions. If the caller has to allocate a return value using a count computed only inside the callee, translation stops. Compare the [scalar and array results](../tests/testthat/_snaps/closure-bindings.md).

### A call with a destination

When `x` is already local, `x <- f(x)` reads and replaces the same binding. `assignment_output()` compares the target with the arguments and the procedure's captured reads and writes. The [direct call](../R/r2f-closures.R) writes a temporary and checks for errors before copying back. The same rule protects `x <- sapply(seq_along(x), function(i) backwards(i))` if `backwards()` reads `x`. The [generated loop](../tests/testthat/_snaps/sapply-iterable-copy.md) finishes every iteration before replacing `x`.

Keep three relationships separate. The closure finds R names where it was defined. Its native procedure is a sibling of other internal procedures, so only the root provides host storage. The procedure that calls it receives its effects.

[Procedure lowering](../R/closure-procedure.R) infers the result and chooses its representation before rendering. A predicate can return a native logical into a local or an integer-backed logical into an R output. Calls with identical definitions can share a procedure. Each call still reports its own effects. See the [predicate snapshots](../tests/testthat/_snaps/local-closure-logical.md).

### A local with more than one writer

For `z <- numeric(n)` followed by `if (flag) z <- solve(a, b)`, the initializer needs storage even when the solve is skipped. The [manifest](../R/manifest.R) reads `z`'s `@allocate_at_write` property. An ordinary assignment clears it, keeping the prologue allocation in either order. A [matrix writer](../R/r2f-matrix-blas.R) can set it on a fresh dynamic local. Each subsequent matrix writer must then [ensure storage](../R/storage.R) before checking the shape, since an earlier branch may have been skipped.

A [declaration](../R/sizes.R) such as `type(x = double(n))` relates `x` to `n` on entry. Rebinding `n` inside the function leaves the stored length of `x` unchanged. A reassignment must respect that length even if the original dimension name now refers to a different value.

For `step <- function() x + 1`, compare `x <- step()` and `x <- (step())`. The direct call needs a temporary because `step` reads its destination. The grouped call needs a temporary for the expression. Both use the stored length of `x`. [Procedure lowering](../R/closure-procedure.R) retains the result's source dimensions. The [call site](../R/r2f-closures.R) maps a dummy's axis to the actual argument's storage. The [generated procedures](../tests/testthat/_snaps/local-closure-control-flow.md) still check the result against the supplied output.

A nested procedure can forward these dimensions to its caller. At the outermost call the expression keeps the declared dimensions for output arguments and prologue allocations. They must be valid before local arrays exist.

A deferred scalar fill has a separate rule. Both `<-` and `<<-` use [`prepare_reassignment()`](../R/r2f-assign.R) to evaluate the scalar and preserve any needed extent before a resize that might discard the source. Compare the [conditional writes](../tests/testthat/_snaps/codegen-conditionals.md) and [captured fills](../tests/testthat/_snaps/constructor-scalar-fill.md).

An earlier assignment may never run. For `if (flag) y <- double(length(x))` followed by another fill, [`is_deferred_local()`](../R/sizes.R) tells both the declaration and the second writer that storage can depend on the statement. A whole-array assignment can allocate implicitly. A scalar fill, call or callback must supply its own dimensions before writing. For a local declared with an `NA` axis, [`iterable_storage_view()`](../R/r2f-iterables-helpers.R) gives `sapply(y, f)` and `sapply(seq_along(y), g)` the same stored length.

## Checking a change

Start with a small function that exercises the [supported R semantics](../vignettes/quickr-semantics.Rmd). Use [`expect_quick_identical()` and `expect_translation_snapshots()`](../tests/testthat/helper.R) together. In a generated diff, follow the scope of each temporary, the order of guards and writes, and the agreement between the Fortran arguments and C prototype. For a replacement, check both [index lowering](../R/r2f-subscript.R) and the [write destination](../R/r2f-subscript-assign.R).

Run a focused set from the package root.

```r
devtools::test(
  filter = "closure-bindings|operand-order|sapply-iterable-copy|codegen-conditionals"
)
```
