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
| `value` | `sum(numeric(n))` | An expression with its full shape |
| `assignment` | `x <- numeric(n)` | A scalar to broadcast into the destination |
| `fill` | `c(numeric(n), 1)` | A scalar with a count that the constructor supplies |
| `index` | `x[(i:j)]` | A section in a subscript |
| `loop` | `for (i in seq_along(x))` | Bounds for a Fortran loop |

[Parentheses](../R/r2f-core-handlers.R) forward the request and preserve the translated value's properties. For example, `!(x)` needs the same single conversion from integer storage as `!x`. In `x[i + j]`, the addition receives the index request and asks for ordinary values for `i` and `j`.

Record shared [builtin facts](../R/builtin-facts.R) once. For example, `abs` takes one argument and is pure arithmetic. Each consumer checks what else it needs. The short-circuit handler can evaluate `abs(x) > 0` eagerly when `x` is a scalar double. A supplied closure argument can use `sqrt(abs(x))` because the argument to the square root is nonnegative. A local definition of `abs` invalidates both shortcuts.

## Tracing a change

### A read followed by a write

In `x + change()`, let `x` start at 2 and let `change()` set it to 5 and return 1. Translating the name `x` produces text. The generated addition would read 5 if the call ran first.

[`capture_operands()`](../R/hoist.R) lowers each operand once into a buffer. The first has a pending read of the root binding for `x`. The second has a call that writes the same binding. `replay_operands()` saves 2 before emitting the call. The addition then returns 3. An unrelated write or an earlier value already stored in a temporary needs no copy. See the [generated examples](../tests/testthat/_snaps/operand-order.md).

Use `lower_ordered()` when an operand needs extra information such as a transpose flag. A handler with its own evaluation order can capture operands and consume them at different points. For example, the [reduction handler](../R/r2f-reductions.R) can consume each argument of a dynamic minimum before evaluating the next one.

### A lazy operand with effects

Consider `flag && predicate()` where the predicate draws one random number and then fails. The [short-circuit handler](../R/r2f-logical.R) evaluates the left side unconditionally. It lowers the effectful right side with deferred errors inside a branch. With a false flag there is no draw. With a true flag the draw precedes the diagnostic.

Use `hoist$capture()` to buffer code that needs the current statement's temporaries. Replay through `replay_into()` so a runtime guard travels with the code. Use `capture_block()` when a branch needs a shorter temporary lifetime. If a later operand fails to translate, ordered lowering preserves earlier effects before the branch reports the diagnostic.

See the [lazy closure and loop snapshots](../tests/testthat/_snaps/codegen-conditionals.md).

### A call with a destination

The [assignment handler](../R/r2f-assign.R) resolves the target in the current frame and reserves its native name. In `v <- inc(v)` inside a function with formal `v`, the call still reads the argument. `finish_assignment()` installs the new local after lowering the right-hand side.

When `x` is already local, `x <- f(x)` reads and replaces the same binding. `assignment_output()` compares the target with the arguments and the procedure's captured reads and writes. The [direct call](../R/r2f-closures.R) writes a temporary and checks for errors before copying back. The same rule protects `x <- sapply(seq_along(x), function(i) backwards(i))` if `backwards()` reads `x`. The [generated loop](../tests/testthat/_snaps/sapply-iterable-copy.md) finishes every iteration before replacing `x`.

Keep three relationships separate. The closure finds R names where it was defined. Its native procedure is a sibling of other internal procedures, so only the root provides host storage. The procedure that calls it receives its effects.

[Procedure lowering](../R/closure-procedure.R) infers the result and chooses its representation before rendering. A predicate can return a native logical into a local or an integer-backed logical into an R output. Calls with identical definitions can share a procedure. Each call still reports its own effects. See the [predicate snapshots](../tests/testthat/_snaps/local-closure-logical.md).

### A local with more than one writer

For `z <- numeric(n)` followed by `if (flag) z <- solve(a, b)`, the initializer needs storage even when the solve is skipped. An ordinary writer keeps the prologue allocation regardless of which write appears first. A dynamic local written only through guarded [BLAS or LAPACK operations](../R/r2f-matrix-blas.R) can allocate at the write. A later write must account for an earlier branch that never ran.

A [declaration](../R/sizes.R) such as `type(x = double(n))` relates `x` to `n` on entry. Rebinding `n` inside the function leaves the stored length of `x` unchanged. A reassignment must respect that length even if the original dimension name now refers to a different value.

A deferred scalar fill has a separate rule. Both `<-` and `<<-` use [`prepare_reassignment()`](../R/r2f-assign.R) to evaluate the scalar and preserve any needed extent before a resize that might discard the source. Compare the [conditional writes](../tests/testthat/_snaps/codegen-conditionals.md) and [captured fills](../tests/testthat/_snaps/constructor-scalar-fill.md).

## Checking a change

Start with a small function that exercises the [supported R semantics](../vignettes/quickr-semantics.Rmd). Use [`expect_quick_identical()` and `expect_translation_snapshots()`](../tests/testthat/helper.R) together. In a generated diff, follow the scope of each temporary, the order of guards and writes, and the agreement between the Fortran arguments and C prototype. For a replacement, check both [index lowering](../R/r2f-subscript.R) and the [write destination](../R/r2f-subscript-assign.R).

Run a focused set from the package root.

```r
devtools::test(
  filter = "operand-order|sapply-iterable-copy|codegen-conditionals|constructor-scalar-fill"
)
```
