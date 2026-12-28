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
| What does a procedure change?                | [Call registration](../R/scope-effects.R) reports captured writes and error use to the caller. [Loop lowering](../R/r2f-control-flow.R) considers only writes recorded while lowering that loop.          |
| Where is an array allocated?                 | [Storage policy](../R/storage.R) distinguishes block temporaries, ordinary local assignments and conditional BLAS writes. The [manifest](../R/manifest.R) supplies declarations and prologue allocations. |
| What crosses the native boundary?            | [Return bindings](../R/returns.R) retain list names and duplicates. The [C wrapper](../R/c-wrapper.R) checks inputs, allocates each new result once and constructs the R return value.                    |

For a new operation, follow a nearby handler such as [`rev()`](../R/r2f-rev.R). Lower each operand through `r2f()` with the statement's hoist. Keep operand validation, type inference and Fortran syntax in the handler. Opt into a direct destination only if the operation can preserve input reads and check the destination shape before writing.

## Three traces for review

### A lazy operand with effects

Consider `flag && predicate()` where the predicate draws one random number and then fails. The [short-circuit handler](../R/r2f-logical.R) evaluates the left side unconditionally. It lowers the effectful right side with deferred errors inside a branch. With a false flag there is no draw. With a true flag the draw precedes the diagnostic.

Use `hoist$capture()` to buffer code that needs the current statement's temporaries. Replay through `replay_into()` so a runtime guard travels with the code. Use `capture_block()` when a branch needs a shorter temporary lifetime. For ordered operands, [`lower_r2f_operand_in_order()`](../R/hoist.R) preserves earlier effects on failure. It does not snapshot every earlier array read against later mutation.

See the [lazy closure and loop snapshots](../tests/testthat/_snaps/codegen-conditionals.md).

### A call with a destination

For `x <- f(x)`, the [assignment](../R/r2f-assign.R) resolves the local closure. The [direct call handler](../R/r2f-closures.R) uses a temporary because the call reads its destination. The error check precedes the copy to `x`. An [`sapply()` callback](../R/r2f-sapply.R) has a different destination for each iteration.

Keep three relationships separate. The closure finds R names where it was defined. Its native procedure is a sibling of other internal procedures, so only the root provides host storage. The procedure that calls it receives its effects.

[Procedure lowering](../R/closure-procedure.R) infers the result and chooses its representation before rendering. A predicate can return a native logical into a local or an integer-backed logical into an R output. Calls with identical definitions can share a procedure. Each call still reports its own effects. See the [predicate snapshots](../tests/testthat/_snaps/local-closure-logical.md).

### A local with more than one writer

For `z <- numeric(n)` followed by `if (flag) z <- solve(a, b)`, the initializer needs storage even when the solve is skipped. An ordinary writer keeps the prologue allocation regardless of which write appears first. A dynamic local written only through guarded [BLAS or LAPACK operations](../R/r2f-matrix-blas.R) can allocate at the write. A later write must account for an earlier branch that never ran.

A [declaration](../R/sizes.R) such as `type(x = double(n))` relates `x` to `n` on entry. Rebinding `n` inside the function leaves the stored length of `x` unchanged. A reassignment must respect that length even if the original dimension name now refers to a different value.

A deferred scalar fill has a separate rule. The [assignment](../R/r2f-assign.R) evaluates the scalar before a resize that might discard its source. Compare the [conditional writes](../tests/testthat/_snaps/codegen-conditionals.md) and [deferred fills](../tests/testthat/_snaps/codegen-storage.md).

## Checking a change

Start with a small function that exercises the [supported R semantics](../vignettes/quickr-semantics.Rmd). Use [`expect_quick_identical()` and `expect_translation_snapshots()`](../tests/testthat/helper.R) together. In a generated diff, follow the scope of each temporary, the order of guards and writes, and the agreement between the Fortran arguments and C prototype. For a replacement, check both [index lowering](../R/r2f-subscript.R) and the [write destination](../R/r2f-subscript-assign.R).

Run a focused set from the package root.

```r
devtools::test(
  filter = "local-closure-logical|codegen-conditionals|codegen-storage"
)
```
