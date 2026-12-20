# Package and shared-directive boundaries

## Current ownership contract

CPU, family and dialect semantics belong in package definitions and their
specialized execution boundaries. The shared assembler owns generic source
processing, symbol handling, layout and output. A package is data selected by the
source or CLI; package metadata does not make instruction-specific behavior
generic.

Generic directives such as `.byte`, `.word` and `.org` use shared directive and
expression processing. They must not dispatch through a CPU/family operand parser
or instruction encoder. Dot-prefixed statement names are resolved by shared
directive, macro and segment handling. If a dot-prefixed name cannot be resolved,
it reports a directive error before instruction processing.

Native package metadata and loading live in
[`packages/`](../../native/motorola68000/amigaos/packages/) and
[`native_package_build.rs`](../../crates/opforge-asm/src/native_package_build.rs).
The native source boundary is implemented in
[`prepare.asm`](../../native/motorola68000/amigaos/assembler/prepare/prepare.asm)
and the shared driver in
[`driver.asm`](../../native/motorola68000/amigaos/assembler/driver.asm). Keep
target-specific selection and encoding behind package-owned data and their
specialized VM or assembler services.

State directives such as 65816 `.assume` use package-declared operand shapes,
aliases, ranges, state requirements and ordered writes. Shared preparation
recognizes the declared shape, binds scalar expressions and retains their
prepared operands. The live layout session evaluates them using its current
symbols and applies a directive's writes atomically. Instruction state
effects use the same active state and can require a packaged state value.
The current native package carries this state table.

In BS45, a selector can supply a second scalar to a value program from the
logical PC, a numeric state slot or the existing expression observations.
ValueVM receives only the scalar inputs and performs packaged arithmetic and
range checks. The selector records position dependence for layout. The 65816
package uses this path for bank and direct-page selection and declares its
instruction effects through the same state plan. Regenerate external packages
when updating a native deployment to BS45.

## Focused evidence and limits

[`native_shared_directive_boundary.rs`](../../crates/opforge-asm/src/tests/native_shared_directive_boundary.rs)
checks live Rust output for `.byte`, `.word`, `.long`, grouped and immediate
expressions, ordinary instructions and unknown dot-prefixed names. It also locks
the native preparation path's directive-before-instruction dispatch and shared
scalar expression route. The test covers this focused boundary only; it does not establish
complete expression, language, output or CPU-family parity.

Current native completion status, including full opcore and CPU-family gaps, is
tracked in the [native assembler plan](native-runtime-reset.md). Fresh completed
native proof must follow the
[native parity contract](../../agents/rules/native-rust-parity-porting.md).

## Engineering note — validating CPU family contributions

The [package builder](../../crates/opforge-vm/src/builder.rs) already collects
instruction programs and mode selectors through the
[registry](../../crates/opforge-registry/src/registry.rs). Consider three
checks on that path in a future review.

1. **Check ownership before combining contributions.** While the builder still
   knows which family supplied each descriptor, check that its declared owner
   is that family or one of its CPUs or dialects. Test a valid CPU owner, an
   unknown owner and a registered CPU belonging to another family.
2. **Check selector targets after collecting programs.** For selectors that
   require a statically identifiable program, apply the runtime lookup rules
   to the complete package. Test both a missing target and a valid target
   collected after its selector.
   Preserve the [runtime diagnostic](../../crates/opforge-vm/src/runtime_tests.rs)
   for programs that can only be resolved during execution.
3. **Test registration order.** Register the same two families in opposite
   orders in separate registries. With identical build settings, compare the
   serialized package bytes. Building twice from one registry would miss a
   dependency on insertion order.
