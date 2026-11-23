# 8. Separate target packages from compiled source

[Course](README.md) · [Previous: layout](07-layout-and-reachability.md) · [Next: tokenization](09-tokenizer-and-parser.md)

**Outcome:** follow a target definition into a runtime model without confusing
it with a module object. **18 minutes:** 3 recap, 6 reading, 6 tracing, 3 checking.

## Recap — 3 minutes

The course source asks for 6502 instruction meaning. The executable doing the
assembly can run on a modern host or on an Amiga. Which CPU is the host, and
which is the assembled target?

## Read — 6 minutes

1. [Family registration](../../../crates/opforge-families/src/lib.rs),
   `register_mos6502_family_stack` and `register_motorola68000_family_stack`.
   Read the registration calls only; do not enter each CPU module.
2. [Runtime model](../../../crates/opforge-vm/src/runtime_model_core.rs),
   `RuntimeModelCore::from_registry` and `from_package_bytes` (about 10 lines).
   Then scan `RuntimeModelCore`'s fields (about 40 lines).
3. [Native serializer](../../../crates/opforge-asm/src/native_runtime_package.rs),
   `prepare_package` and `prepare_package_with_names` (about 26 lines).
   Compare their inputs with the course source: where would source lines enter?

Use [the format table](../packages-and-vms.md#the-different-binary-formats) as a
lookup sheet, not an additional reading assignment.

## Trace — 6 minutes

Draw: family/CPU registrations → hierarchy package → runtime model → resolved
native target package. Label the first three arrows with the functions you read.
The last serializer consumes a resolved hierarchy; you need not inspect every
table it writes.

Put these items in separate columns: package tokenizer grammar, 6502 register
descriptors, the source symbol `COUNT`, and the output byte at `$0801`.
Which describe reusable target behavior, and which belong to this assembly?

Then imagine two unrelated source projects choosing 6502. Explain why they can
share a runtime package even though their symbol bindings and emitted bytes differ.

## Check — 3 minutes

1. Does `prepare_package` take this project's source text?
2. Is `.ofm` another extension for the target runtime package?
3. Does a package-aware Amiga assembler imply a 68000-only assembled target?

<details><summary>Check your reasoning</summary>

1. No. Its inputs are `RuntimeModelCore` and `ResolvedHierarchy`; it serializes
   target/runtime behavior. `COUNT` is a source-project definition.
2. No. Native `.ofm` stores compiled module/interface/link information; BS43
   runtime packages describe target execution. They have different consumers.
3. No. Host machine code and assembled target are independent roles. Shared
   language behavior remains shared when selecting another CPU package.

</details>

**Deliverable:** the four-box package diagram plus your two-column classification.
The current pipeline also contains specialized family services; this lesson
does not claim every instruction route is already pure bytecode.
